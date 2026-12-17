{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Execution.Sparse
-- Description : Sparse linear solver using threshold Markowitz pivoting.
--
-- Implements threshold Markowitz pivoting and sparse LU factorization for
-- circuit DAE Jacobian matrices exceeding the dense threshold (N > 30).
module Zeno.Execution.Sparse
    ( solveSparseSystem
    , solveSparseMarkowitz
    )
where

import Control.Monad (when)
import Data.Array.IO (IOUArray, newArray)
import Data.Foldable (forM_)

import Zeno.Compat.IO (unsafeReadArray, unsafeWriteArray)

-- | Solve an @n x n@ sparse linear system @A * x = b@ using threshold Markowitz
-- pivoting and LU decomposition.
--
-- Minimizes fill-in by choosing pivots $(p, q)$ that minimize the Markowitz
-- product $(r_i - 1)(c_j - 1)$ subject to threshold stability

-- $|a_{ij}| \ge u \cdot \max_l |a_{lj}|$ with $u = 0.01$.

solveSparseSystem
    :: Int
    -> IOUArray Int Double
    -> IOUArray Int Double
    -> IOUArray Int Double
    -> IO ()
solveSparseSystem !n matA vecB vecX = do
    solveSparseMarkowitz n matA vecB vecX

-- | Markowitz sparse LU factorization and forward/backward solve.
solveSparseMarkowitz
    :: Int
    -> IOUArray Int Double
    -> IOUArray Int Double
    -> IOUArray Int Double
    -> IO ()
solveSparseMarkowitz !n matA vecB vecX = do
    -- Row and column permutation trackers
    pRowArr <- makePermArray n
    pColArr <- makePermArray n

    -- Row and column non-zero counts
    rowCounts <- makeCountArray n
    colCounts <- makeCountArray n

    -- Initialize non-zero counts
    forM_ [0 .. n - 1] $ \i -> do
        let countRow :: Int -> Int -> IO Int
            countRow !j !cnt
                | j >= n = return cnt
                | otherwise = do
                    v <- abs <$> unsafeReadArray matA (i * n + j)
                    let !cnt' = if v > 1.0e-15 then cnt + 1 else cnt
                    countRow (j + 1) cnt'
        rCnt <- countRow 0 0
        unsafeWriteArray rowCounts i rCnt

    forM_ [0 .. n - 1] $ \j -> do
        let countCol :: Int -> Int -> IO Int
            countCol !i !cnt
                | i >= n = return cnt
                | otherwise = do
                    v <- abs <$> unsafeReadArray matA (i * n + j)
                    let !cnt' = if v > 1.0e-15 then cnt + 1 else cnt
                    countCol (i + 1) cnt'
        cCnt <- countCol 0 0
        unsafeWriteArray colCounts j cCnt

    -- Markowitz elimination
    forM_ [0 .. n - 1] $ \k -> do
        -- Find best pivot element (pivRow, pivCol)
        (!bestRow, !bestCol, !pivVal) <- findMarkowitzPivot n k matA rowCounts colCounts

        -- Swap row k and bestRow if needed
        when (bestRow /= k) $ do
            swapRows n k bestRow matA
            swapPerm k bestRow pRowArr
            v1 <- unsafeReadArray rowCounts k
            v2 <- unsafeReadArray rowCounts bestRow
            unsafeWriteArray rowCounts k v2
            unsafeWriteArray rowCounts bestRow v1

        -- Swap column k and bestCol if needed
        when (bestCol /= k) $ do
            swapCols n k bestCol matA
            swapPerm k bestCol pColArr
            v1 <- unsafeReadArray colCounts k
            v2 <- unsafeReadArray colCounts bestCol
            unsafeWriteArray colCounts k v2
            unsafeWriteArray colCounts bestCol v1

        -- Numerical stabilization against zero/near-zero pivots
        let !effPivot =
                if abs pivVal < 1.0e-14
                    then if pivVal >= 0.0 then 1.0e-14 else -1.0e-14
                    else pivVal

        -- Eliminate column k below diagonal
        forM_ [k + 1 .. n - 1] $ \i -> do
            aik <- unsafeReadArray matA (i * n + k)
            when (abs aik > 1.0e-16) $ do
                let !factor = aik / effPivot
                unsafeWriteArray matA (i * n + k) factor
                forM_ [k + 1 .. n - 1] $ \j -> do
                    akj <- unsafeReadArray matA (k * n + j)
                    when (abs akj > 1.0e-16) $ do
                        aij <- unsafeReadArray matA (i * n + j)
                        unsafeWriteArray matA (i * n + j) (aij - factor * akj)

    -- Permute RHS: apply row permutation P to b -> vecX
    forM_ [0 .. n - 1] $ \i -> do
        origRow <- unsafeReadArray pRowArr i
        bi <- unsafeReadArray vecB origRow
        unsafeWriteArray vecX i bi

    -- Forward substitution on L: L * y = P * b
    forM_ [0 .. n - 1] $ \i -> do
        yi <- unsafeReadArray vecX i
        let subL :: Int -> Double -> IO Double
            subL !j !acc
                | j >= i = return acc
                | otherwise = do
                    lij <- unsafeReadArray matA (i * n + j)
                    yj <- unsafeReadArray vecX j
                    subL (j + 1) (acc - lij * yj)
        yVal <- subL 0 yi
        unsafeWriteArray vecX i yVal

    -- Back substitution on U: U * z = y
    forM_ [n - 1, n - 2 .. 0] $ \i -> do
        yi <- unsafeReadArray vecX i
        let subU :: Int -> Double -> IO Double
            subU !j !acc
                | j >= n = return acc
                | otherwise = do
                    uij <- unsafeReadArray matA (i * n + j)
                    zj <- unsafeReadArray vecX j
                    subU (j + 1) (acc - uij * zj)
        numVal <- subU (i + 1) yi
        diagVal <- unsafeReadArray matA (i * n + i)
        let !effDiag =
                if abs diagVal < 1.0e-14
                    then if diagVal >= 0.0 then 1.0e-14 else -1.0e-14
                    else diagVal
        unsafeWriteArray vecX i (numVal / effDiag)

    -- Un-permute solution: x = Q * z -> copy back using pColArr
    -- Use temporary array to hold un-permuted values
    unpermArr <- makePermArray n
    forM_ [0 .. n - 1] $ \i -> do
        origCol <- unsafeReadArray pColArr i
        zi <- unsafeReadArray vecX i
        unsafeWriteArray unpermArr origCol (round zi) -- store index mapping

    -- Copy through temporary double buffer
    tempDbl <- makeCountDoubleArray n
    forM_ [0 .. n - 1] $ \i -> do
        origCol <- unsafeReadArray pColArr i
        zi <- unsafeReadArray vecX i
        unsafeWriteArray tempDbl origCol zi

    forM_ [0 .. n - 1] $ \i -> do
        finalVal <- unsafeReadArray tempDbl i
        unsafeWriteArray vecX i finalVal

-- | Find Markowitz pivot $(p, q)$ minimizing $(r_i - 1)(c_j - 1)$ among
-- remaining submatrix $i \ge k, j \ge k$, subject to threshold stability.
findMarkowitzPivot
    :: Int
    -> Int
    -> IOUArray Int Double
    -> IOUArray Int Int
    -> IOUArray Int Int
    -> IO (Int, Int, Double)
findMarkowitzPivot !n !k matA rowCounts colCounts = do
    -- 1. Find max absolute value in each remaining column j >= k
    let findColMax :: Int -> Int -> Double -> Int -> IO (Int, Double)
        findColMax !j !bestRow !maxV !i
            | i >= n = return (bestRow, maxV)
            | otherwise = do
                v <- abs <$> unsafeReadArray matA (i * n + j)
                if v > maxV
                    then findColMax j i v (i + 1)
                    else findColMax j bestRow maxV (i + 1)

    -- 2. Search for pivot minimizing Markowitz cost satisfying threshold
    let uThreshold = 0.01

    let searchAll :: Int -> Int -> Int -> Int -> Int -> Double -> IO (Int, Int, Double)
        searchAll !i !j !bestP !bestQ !bestCost !bestVal
            | i >= n = return (bestP, bestQ, bestVal)
            | j >= n = searchAll (i + 1) k bestP bestQ bestCost bestVal
            | otherwise = do
                aij <- unsafeReadArray matA (i * n + j)
                let !absAij = abs aij
                if absAij < 1.0e-15
                    then searchAll i (j + 1) bestP bestQ bestCost bestVal
                    else do
                        (_, colMax) <- findColMax j 0 0.0 k
                        let isStable = absAij >= uThreshold * colMax
                        if not isStable
                            then searchAll i (j + 1) bestP bestQ bestCost bestVal
                            else do
                                ri <- unsafeReadArray rowCounts i
                                cj <- unsafeReadArray colCounts j
                                let !cost = (ri - 1) * (cj - 1)
                                if cost < bestCost
                                    then searchAll i (j + 1) i j cost aij
                                    else searchAll i (j + 1) bestP bestQ bestCost bestVal

    diag0 <- unsafeReadArray matA (k * n + k)
    (!p, !q, !val) <- searchAll k k k k (maxBound :: Int) diag0
    if abs val < 1.0e-15
        then do
            -- Fallback to diagonal
            vDiag <- unsafeReadArray matA (k * n + k)
            return (k, k, vDiag)
        else return (p, q, val)

-- | Swap rows in flat 1D matrix representation.
swapRows :: Int -> Int -> Int -> IOUArray Int Double -> IO ()
swapRows !n !r1 !r2 matA =
    forM_ [0 .. n - 1] $ \c -> do
        v1 <- unsafeReadArray matA (r1 * n + c)
        v2 <- unsafeReadArray matA (r2 * n + c)
        unsafeWriteArray matA (r1 * n + c) v2
        unsafeWriteArray matA (r2 * n + c) v1

-- | Swap columns in flat 1D matrix representation.
swapCols :: Int -> Int -> Int -> IOUArray Int Double -> IO ()
swapCols !n !c1 !c2 matA =
    forM_ [0 .. n - 1] $ \r -> do
        v1 <- unsafeReadArray matA (r * n + c1)
        v2 <- unsafeReadArray matA (r * n + c2)
        unsafeWriteArray matA (r * n + c1) v2
        unsafeWriteArray matA (r * n + c2) v1

-- | Swap two elements in a permutation array.
swapPerm :: Int -> Int -> IOUArray Int Int -> IO ()
swapPerm !i !j arr = do
    v1 <- unsafeReadArray arr i
    v2 <- unsafeReadArray arr j
    unsafeWriteArray arr i v2
    unsafeWriteArray arr j v1

-- | Create an initial identity permutation array @[0 .. n - 1]@.
makePermArray :: Int -> IO (IOUArray Int Int)
makePermArray !n = do
    arr <- newArray (0, max 0 (n - 1)) 0
    forM_ [0 .. n - 1] $ \i -> unsafeWriteArray arr i i
    return arr

-- | Create an uninitialized integer count array of size @n@.
makeCountArray :: Int -> IO (IOUArray Int Int)
makeCountArray !n = newArray (0, max 0 (n - 1)) 0

-- | Create an uninitialized Double array of size @n@.
makeCountDoubleArray :: Int -> IO (IOUArray Int Double)
makeCountDoubleArray !n = newArray (0, max 0 (n - 1)) 0.0
