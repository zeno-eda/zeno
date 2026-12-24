{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Execution.AC.ComplexSolver
-- Description : Unboxed complex linear system solver for AC frequency analysis
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module implements an allocation-free complex linear equation solver
-- for $(G + j\omega C)\tilde{x} = \tilde{b}$. It uses parallel unboxed arrays
-- for the real and imaginary parts with partial pivoting Gaussian elimination.
--
module Zeno.Execution.AC.ComplexSolver
    ( solveComplexLinearSystem
    )
where

import Control.Monad (when)
import Data.Array.IO (IOUArray)

import Zeno.Compat.IO (unsafeReadArray, unsafeWriteArray)
import Zeno.Execution.AC.Types
    ( ACSolverBuffers (..)
    , ACSystemMatrices (..)
    , ACSystemState (..)
    , AngularFreq (..)
    )

-- | Solve the complex linear system $(G + j\omega C)\tilde{x} = \tilde{b}$.
--
-- Linearized matrices $G$ and $C$ as well as scratch arrays and
-- stimulus/solution vectors are encapsulated within @ACSystemState@.
-- Returns @True@ if Gaussian elimination succeeds, or @False@ if singular.
solveComplexLinearSystem :: ACSystemState -> AngularFreq -> IO Bool
solveComplexLinearSystem !sys !(AngularFreq omega) = do
    let mats = acSysMatrices sys
        bufs = acSysBuffers sys
        !n = acMatDim mats
        !n2 = n * n
        matG = acMatG mats
        matC = acMatC mats
        workRe = acWorkRe bufs
        workIm = acWorkIm bufs
        rhsRe = acRhsRe bufs
        rhsIm = acRhsIm bufs
        solRe = acSolRe bufs
        solIm = acSolIm bufs
    initLoop matG matC workRe workIm 0 n2
    initRhs rhsRe rhsIm solRe solIm n 0
    elimStep workRe workIm solRe solIm n 0 >>= \case
        False -> pure False
        True -> do
            backSubstitute workRe workIm solRe solIm n (n - 1)
            pure True
    where
        initLoop
            :: IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> Int
            -> Int
            -> IO ()
        initLoop !mg !mc !wr !wi !idx !total
            | idx >= total = pure ()
            | otherwise = do
                gVal <- unsafeReadArray mg idx
                cVal <- unsafeReadArray mc idx
                unsafeWriteArray wr idx gVal
                unsafeWriteArray wi idx (omega * cVal)
                initLoop mg mc wr wi (idx + 1) total

        initRhs
            :: IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> Int
            -> Int
            -> IO ()
        initRhs !br !bi !sr !si !n !i
            | i >= n = pure ()
            | otherwise = do
                rVal <- unsafeReadArray br i
                iVal <- unsafeReadArray bi i
                unsafeWriteArray sr i rVal
                unsafeWriteArray si i iVal
                initRhs br bi sr si n (i + 1)

        elimStep
            :: IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> Int
            -> Int
            -> IO Bool
        elimStep !wr !wi !sr !si !n !k
            | k >= n = pure True
            | otherwise = do
                (pRow, pMag) <- findPivot wr wi n k k k 0.0
                if pMag < 1.0e-28
                    then pure False
                    else do
                        when (pRow /= k) $ do
                            swapRows wr wi n k pRow 0
                            swapRhs sr si k pRow
                        let !pIdx = k * n + k
                        pr <- unsafeReadArray wr pIdx
                        pi_ <- unsafeReadArray wi pIdx
                        let !denom = pr * pr + pi_ * pi_
                        eliminateRows wr wi sr si n (k + 1) k pr pi_ denom
                        elimStep wr wi sr si n (k + 1)

        findPivot
            :: IOUArray Int Double
            -> IOUArray Int Double
            -> Int
            -> Int
            -> Int
            -> Int
            -> Double
            -> IO (Int, Double)
        findPivot !wr !wi !n !k !r !bestRow !maxMag
            | r >= n = pure (bestRow, maxMag)
            | otherwise = do
                let !idx = r * n + k
                re <- unsafeReadArray wr idx
                im <- unsafeReadArray wi idx
                let !mag = abs re + abs im
                if mag > maxMag
                    then findPivot wr wi n k (r + 1) r mag
                    else findPivot wr wi n k (r + 1) bestRow maxMag

        swapRows
            :: IOUArray Int Double
            -> IOUArray Int Double
            -> Int
            -> Int
            -> Int
            -> Int
            -> IO ()
        swapRows !wr !wi !n !r1 !r2 !c
            | c >= n = pure ()
            | otherwise = do
                let !idx1 = r1 * n + c
                    !idx2 = r2 * n + c
                re1 <- unsafeReadArray wr idx1
                re2 <- unsafeReadArray wr idx2
                im1 <- unsafeReadArray wi idx1
                im2 <- unsafeReadArray wi idx2
                unsafeWriteArray wr idx1 re2
                unsafeWriteArray wr idx2 re1
                unsafeWriteArray wi idx1 im2
                unsafeWriteArray wi idx2 im1
                swapRows wr wi n r1 r2 (c + 1)

        swapRhs
            :: IOUArray Int Double
            -> IOUArray Int Double
            -> Int
            -> Int
            -> IO ()
        swapRhs !sr !si !r1 !r2 = do
            r1Re <- unsafeReadArray sr r1
            r2Re <- unsafeReadArray sr r2
            r1Im <- unsafeReadArray si r1
            r2Im <- unsafeReadArray si r2
            unsafeWriteArray sr r1 r2Re
            unsafeWriteArray sr r2 r1Re
            unsafeWriteArray si r1 r2Im
            unsafeWriteArray si r2 r1Im

        eliminateRows
            :: IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> Int
            -> Int
            -> Int
            -> Double
            -> Double
            -> Double
            -> IO ()
        eliminateRows !wr !wi !sr !si !n !r !k !pr !pi_ !denom
            | r >= n = pure ()
            | otherwise = do
                let !rkIdx = r * n + k
                arkRe <- unsafeReadArray wr rkIdx
                arkIm <- unsafeReadArray wi rkIdx
                let !mr = (arkRe * pr + arkIm * pi_) / denom
                    !mi = (arkIm * pr - arkRe * pi_) / denom
                updateCol wr wi n r k mr mi k
                bkRe <- unsafeReadArray sr k
                bkIm <- unsafeReadArray si k
                brRe <- unsafeReadArray sr r
                brIm <- unsafeReadArray si r
                let !bTermRe = mr * bkRe - mi * bkIm
                    !bTermIm = mr * bkIm + mi * bkRe
                unsafeWriteArray sr r (brRe - bTermRe)
                unsafeWriteArray si r (brIm - bTermIm)
                eliminateRows wr wi sr si n (r + 1) k pr pi_ denom

        updateCol
            :: IOUArray Int Double
            -> IOUArray Int Double
            -> Int
            -> Int
            -> Int
            -> Double
            -> Double
            -> Int
            -> IO ()
        updateCol !wr !wi !n !r !k !mr !mi !c
            | c >= n = pure ()
            | otherwise = do
                let !idxR = r * n + c
                    !idxK = k * n + c
                akcRe <- unsafeReadArray wr idxK
                akcIm <- unsafeReadArray wi idxK
                arcRe <- unsafeReadArray wr idxR
                arcIm <- unsafeReadArray wi idxR
                let !termRe = mr * akcRe - mi * akcIm
                    !termIm = mr * akcIm + mi * akcRe
                unsafeWriteArray wr idxR (arcRe - termRe)
                unsafeWriteArray wi idxR (arcIm - termIm)
                updateCol wr wi n r k mr mi (c + 1)

        backSubstitute
            :: IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> Int
            -> Int
            -> IO ()
        backSubstitute !wr !wi !sr !si !n !k
            | k < 0 = pure ()
            | otherwise = do
                brRe <- unsafeReadArray sr k
                brIm <- unsafeReadArray si k
                (remRe, remIm) <- subtractKnown wr wi sr si n k (k + 1) brRe brIm
                let !pIdx = k * n + k
                pr <- unsafeReadArray wr pIdx
                pi_ <- unsafeReadArray wi pIdx
                let !denom = pr * pr + pi_ * pi_
                    !xkRe = (remRe * pr + remIm * pi_) / denom
                    !xkIm = (remIm * pr - remRe * pi_) / denom
                unsafeWriteArray sr k xkRe
                unsafeWriteArray si k xkIm
                backSubstitute wr wi sr si n (k - 1)

        subtractKnown
            :: IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> Int
            -> Int
            -> Int
            -> Double
            -> Double
            -> IO (Double, Double)
        subtractKnown !wr !wi !sr !si !n !k !c !accRe !accIm
            | c >= n = pure (accRe, accIm)
            | otherwise = do
                let !idx = k * n + c
                akcRe <- unsafeReadArray wr idx
                akcIm <- unsafeReadArray wi idx
                xcRe <- unsafeReadArray sr c
                xcIm <- unsafeReadArray si c
                let !termRe = akcRe * xcRe - akcIm * xcIm
                    !termIm = akcRe * xcIm + akcIm * xcRe
                subtractKnown
                    wr
                    wi
                    sr
                    si
                    n
                    k
                    (c + 1)
                    (accRe - termRe)
                    (accIm - termIm)
