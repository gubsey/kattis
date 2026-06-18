#!/usr/bin/env cabal
{- cabal:
build-depends: base, containers, vector
-}

import Data.List
import qualified Data.Set as S
import Data.Vector (Vector, (!), (//))
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV

data Network = Network
    { size :: Int
    , edges :: S.Set [Int]
    }
    deriving (Show)

dfs :: Vector (Vector Bool) -> [Int]
dfs v = f (V.replicate (V.length v) False) [0]
  where
    f u [] = []
    f u (c : stack)
        | u ! c = f u stack
        | otherwise = f (V.modify (\mv -> MV.write mv c True) u) ([i | (i, b) <- zip [0 ..] . V.toList $ (v ! c), b] ++ stack)

dfs2 n = f S.empty [0]
  where
    f u [] = []
    f u (c : stack)
        | S.member c u = f u stack
        | otherwise =
            c
                : f
                    (S.insert c u)
                    ( (++ stack)
                        . filter (\x -> (not . S.member x $ u) && S.member (sort [c, x]) (edges n))
                        $ [0 .. size n - 1]
                    )

isDisjoint v = (== V.length v) . length . dfs $ v

edgeSets [[0, 0]] = []
edgeSets ([a, b] : xs) = x : r
  where
    x =
        Network
            { size = a
            , edges = foldr S.insert S.empty [sort pair | pair <- take b xs]
            }
    r = edgeSets . drop b $ xs

caseGraphs [[0, 0]] = []
caseGraphs ([a, b] : xs) = x : r
  where
    v = V.generate a (\_ -> V.replicate a False)
    u (a, b) v = v // [(a, V.modify (\mv -> MV.write mv b True) (v ! a))]
    x = foldr u v $ concat $ [[(i, j), (j, i)] | [i, j] <- take b xs]
    r = caseGraphs . drop b $ xs

main = do
    input <- getContents
    let tups = [map read . words $ x | x <- lines input] :: [[Int]]
    let cgs = caseGraphs tups

    mapM_ print $ map dfs2 $ edgeSets tups
    print cgs
    print . map dfs $ cgs
