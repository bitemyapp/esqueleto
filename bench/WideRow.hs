{-# LANGUAGE GADTs #-}

-- Run with cabal bench wide-row. No database or SQL generation is involved.
module Main where

import Control.Exception (evaluate)
import Control.Monad (forM_, unless)
import Data.Int (Int64)
import Database.Esqueleto.Experimental (Value(..), (:&)(..))
import Database.Esqueleto.Internal.Internal (SqlSelect(..))
import Database.Persist (PersistValue(..))
import GHC.Conc (getAllocationCounter)
import System.Mem (performGC)
import Text.Printf (printf)

-- Each association of (:&) has a different result type. Keep its SqlSelect
-- dictionary together with a check that consumes exactly the corresponding
-- input columns, in order. Checking takes linear time for every shape.
data Projection where
    Projection
        :: SqlSelect a r
        => (r -> [PersistValue] -> [PersistValue])
        -> Projection

column :: Projection
column = Projection check
  where
    check (Value n) (PersistInt64 m : rest) | n == m = rest
    check _ _ = error "decoded column did not match input"

pair :: Projection -> Projection -> Projection
pair (Projection f) (Projection g) =
    Projection $ \(a :& b) row -> g b (f a row)

balanced :: [Projection] -> Projection
balanced [] = error "empty projection"
balanced [p] = p
balanced ps = pair (balanced l) (balanced r)
  where
    (l, r) = splitAt (length ps `div` 2) ps

decode :: Projection -> [PersistValue] -> Bool
decode (Projection check) row =
    case sqlSelectProcessRow row of
        Left err -> error (show err)
        Right result -> null (check result row)

rowCount :: Int64
rowCount = 1024

-- Warm up each decoder on a separate row to exclude building the projection
-- and computing column counts from the measured allocations.
bytesPerRow :: [PersistValue] -> [[PersistValue]] -> Projection -> IO Int64
bytesPerRow warmup rows projection = do
    let run = decode projection
    unless (run warmup) $ fail "warmup left unconsumed columns"
    performGC
    before <- getAllocationCounter
    ok <- evaluate (all run rows)
    after <- getAllocationCounter
    unless ok $ fail "unconsumed columns"
    pure $ (before - after) `div` rowCount

-- Only change the association between groups. Within each group, keep the
-- same right-associated projection of scalar columns.
measure :: [Int] -> IO ()
measure widths = do
    let width = sum widths
        groups = map (\n -> foldr1 pair (replicate n column)) widths
        cell n = evaluate (PersistInt64 $! n)
        row i = mapM cell [i .. i + fromIntegral width - 1]
    warmup <- row 0
    rows <- mapM row [1 .. rowCount]
    let measureShape = bytesPerRow warmup rows
    left <- measureShape (foldl1 pair groups)
    tree <- measureShape (balanced groups)
    right <- measureShape (foldr1 pair groups)
    printf "%7d %8d %12d %12d %12d\n" (length widths) width left tree right

main :: IO ()
main = do
    printf "Bytes allocated per decoded row (%d rows)\n" rowCount
    putStrLn " groups  columns         left     balanced        right"
    forM_ [2, 4, 8, 16, 32, 64, 128] $ \n -> measure (replicate n 1)
    -- A 102-column join with 26 groups of unequal width.
    measure
        [ 1, 3, 3, 7, 3, 4, 1, 2, 4, 16, 3, 2, 2
        , 3, 1, 2, 22, 7, 3, 5, 1, 1, 1, 2, 2, 1
        ]
