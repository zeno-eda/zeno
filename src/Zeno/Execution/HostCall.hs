{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Execution.HostCall
-- Description : Typed host/runtime intrinsic boundary for I/O, diagnostics, and reflection
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module isolates side-effecting runtime and host boundary operations
-- (@std.textio@, @std.env@, @std.reflection@, @assert@, and @report@) behind a
-- single typed interface ('HostCallOp') invoked directly by compiled simulation
-- steps.
module Zeno.Execution.HostCall
    ( HostCallOp (..)
    , instrHostCall
    , execHostCall
    , execHostCallStep
    , execAssertFailureStep
    )
where

-- Standard Libraries
import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.IntMap.Strict as IM
import qualified Data.Text as T

-- Zeno Modules
import Zeno.Elaboration.IR
    ( CallTarget (..)
    , EnvOp
    , ForeignCallSpec (..)
    , Instr (..)
    , Intrinsic (..)
    , MemIndex
    , ReflectionOp
    , TextioOp
    )
import Zeno.Execution.Composite (isConditionTrueM)
import Zeno.Execution.Env (execEnvCall)
import Zeno.Execution.Format (valToString)
import Zeno.Execution.Monad
    ( SimM
    , getSimState
    , modifyProcess
    , readReg
    , runSimM
    )
import Zeno.Execution.Reflection (execReflectionCall)
import Zeno.Execution.TextIO (execTextioCall)
import Zeno.Execution.Types
    ( MemoryPool
    , Process
    , ProcessG (..)
    , ProcessState (..)
    , SimState (..)
    , Step (..)
    , readSimStop
    , recordAssertCount
    , setSimAssertFailed
    , writeProcessPC
    , writeProcessState
    , writeProcessTable
    )

-- | Typed host-boundary operations separated from pure simulation execution.
data HostCallOp
    = -- | @std.textio@ / @ieee.std_logic_textio@ intrinsic call.
      HostTextio !TextioOp ![MemIndex] !MemIndex
    | -- | @std.env@ runtime environment / simulation control intrinsic call.
      HostEnv !EnvOp ![MemIndex] !MemIndex
    | -- | @std.reflection@ runtime reflection intrinsic call.
      HostReflection !ReflectionOp ![MemIndex] !MemIndex
    | -- | @VHPIDIRECT@ foreign subprogram call (not yet supported in VM backend).
      HostForeign !ForeignCallSpec
    | -- | Assertion check with optional diagnostic output and severity update.
      HostAssert !MemIndex !(Either T.Text MemIndex) !Int
    | -- | Report diagnostic output and severity update.
      HostReport !(Either T.Text MemIndex) !Int
    deriving (Show, Eq)

-- | Classify an IR instruction as a 'HostCallOp' if it crosses the host boundary.
instrHostCall :: Instr -> Maybe HostCallOp
instrHostCall (Assert condIdx msg sev) = Just (HostAssert condIdx msg sev)
instrHostCall (Report msg sev) = Just (HostReport msg sev)
instrHostCall (Call (NativeIntrinsic (IntrinTextio op)) acts rd) = Just (HostTextio op acts rd)
instrHostCall (Call (NativeIntrinsic (IntrinEnv op)) acts rd) = Just (HostEnv op acts rd)
instrHostCall (Call (NativeIntrinsic (IntrinReflection op)) acts rd) =
    Just (HostReflection op acts rd)
instrHostCall (Call (NativeIntrinsic (IntrinForeign spec)) _ _) = Just (HostForeign spec)
instrHostCall _ = Nothing

-- | Format and record an assert or report diagnostic inside 'SimM'.
emitDiagnostic :: Bool -> Either T.Text MemIndex -> Int -> SimM ()
emitDiagnostic allowPassed eMsg sev = do
    state <- getSimState
    let enabled = IM.findWithDefault True sev (simAssertEnabled state)
    when (enabled || allowPassed) $ do
        msg <- resolveMsg eMsg
        when (enabled || (allowPassed && msg == "PASSED")) $ do
            liftIO $ recordAssertCount state sev
            liftIO $ putStrLn (severityPrefix sev ++ ": " ++ msg)
            when (sev >= 2) $ liftIO $ setSimAssertFailed state
            when (sev >= 3) $ modifyProcess (\p -> p{procState = ProcTerminated})
    where
        resolveMsg (Left txt) = return (T.unpack txt)
        resolveMsg (Right reg) = valToString <$> readReg reg

        severityPrefix 0 = "NOTE"
        severityPrefix 1 = "WARNING"
        severityPrefix 2 = "ERROR"
        severityPrefix 3 = "FAILURE"
        severityPrefix s = "SEVERITY " ++ show s

-- | Execute any 'HostCallOp' inside 'SimM'.
execHostCall :: HostCallOp -> SimM ()
execHostCall (HostTextio tio acts rdest) = execTextioCall tio acts rdest
execHostCall (HostEnv env acts rdest) = execEnvCall env acts rdest
execHostCall (HostReflection rop acts rdest) = execReflectionCall rop acts rdest
execHostCall (HostForeign spec) =
    liftIO
        $ ioError
        $ userError
        $ "VHPIDIRECT foreign call `"
            ++ T.unpack (fcSymbol spec)
            ++ "` is currently supported only with --backend c"
execHostCall (HostAssert condIdx eMsg sev) = do
    condTrue <- isConditionTrueM condIdx
    unless condTrue $ emitDiagnostic False eMsg sev
execHostCall (HostReport eMsg sev) = emitDiagnostic True eMsg sev

{-# NOINLINE execHostCallStep #-}
-- | Execute a 'HostCallOp' from a compiled process 'Step' and continue to @nextStep@.
execHostCallStep :: MemoryPool -> SimState -> Process -> Int -> HostCallOp -> Step -> IO SimState
execHostCallStep mem sState p !nextPC !hOp nextStep =
    runHostSim mem sState p nextPC (execHostCall hOp) nextStep

{-# NOINLINE execAssertFailureStep #-}
-- | Execute the failure branch of an @assert@ from a compiled process 'Step'.
execAssertFailureStep
    :: MemoryPool
    -> SimState
    -> Process
    -> Int
    -> Either T.Text MemIndex
    -> Int
    -> Step
    -> IO SimState
execAssertFailureStep mem sState p !nextPC eMsg !sev nextStep =
    runHostSim mem sState p nextPC (emitDiagnostic False eMsg sev) nextStep

-- | Shared helper running a host 'SimM' action and resuming or terminating the process.
runHostSim :: MemoryPool -> SimState -> Process -> Int -> SimM () -> Step -> IO SimState
runHostSim mem sState p !nextPC action nextStep = do
    let !p' = p{procPC = nextPC, procState = ProcRunning}
    (_, (s'', p'')) <- runSimM mem sState p' action
    stopped <- readSimStop s''
    case procState p'' of
        ProcRunning
            | stopped -> do
                let pt = simProcs s''
                    pid = procID p''
                writeProcessState pt pid ProcTerminated
                writeProcessPC pt pid nextPC
                return s''
            | otherwise -> runStep nextStep mem s'' p''
        st -> do
            let pt = simProcs s''
                pid = procID p''
            writeProcessState pt pid st
            writeProcessPC pt pid nextPC
            writeProcessTable pt pid p''
            return s''
