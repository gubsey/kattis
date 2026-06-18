#!/usr/bin/env cabal
{- cabal:
build-depends: base, containers, vector
-}

import qualified Data.Set as S
import qualified Data.Vector as V

isDisjoint :: V.Vector (S.Set Int) -> Bool
isDisjoint v = f S.empty [0]
  where
    f u [] = S.size u /= V.length v
    f u (c : stack)
        | S.member c u = f u stack
        | otherwise = f (S.insert c u) ((++ stack) . S.toList . (V.! c) $ v)

isDisjointable v = f [0..V.length v - 1]
  where
   f [] = []
   f (i:xs) =
    let (s1, s2) = S.splitAt 1 $ v V.! i in
    let a = S.elemAt 0 s1 in
    let nv = v V.// [(i, S.delete a $ v V.! i), (a, S.delete i $ v V.! a)] in
    nv : f xs

caseGraphs [(0, 0)] = []
caseGraphs ((a, b) : xs) = x : r
  where
    v = V.fromList [S.empty | _ <- [0 .. a - 1]]
    u (a, b) v = v V.// [(a, S.insert b . (V.! a) $ v)]
    x = foldr u v $ concat $ [[(i, j), (j, i)] | (i, j) <- take b xs]
    r =
        caseGraphs
            . drop b
            $ xs

main = do
    input <- getContents
    let tups = [(\(a : b : _) -> (a, b)) . map read . words $ x | x <- lines input] :: [(Int, Int)]
    let cgs = caseGraphs tups
    mapM_ (print . isDisjointable) $ cgs
