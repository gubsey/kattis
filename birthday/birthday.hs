#!/usr/bin/env cabal
{- cabal:
build-depends: base, containers, vector
-}

import qualified Data.Set as S
import qualified Data.Vector as V

caseGraphs [(0, 0)] = []
caseGraphs ((a, b) : xs) = x : r
  where
    v = V.fromList [S.empty | _ <- [0 .. a - 1]]
    u (a, b) v = v V.// [(a, S.insert b . (V.! a) $ v)]
    x = foldr u v $ concat $ [[(i, j), (j, i)] | (i, j) <- take b xs]
    r = caseGraphs . drop b $ xs

main = do
    input <- getContents
    let tups = [(\(a : b : _) -> (a, b)) . map read . words $ x | x <- lines input] :: [(Int, Int)]
    let cgs = caseGraphs tups
    mapM_ print cgs
