#!/usr/bin/env cabal
{- cabal:
build-depends: base, containers, vector
-}

import System.IO.Unsafe (unsafePerformIO)

import Data.List
import qualified Data.Set as S
import qualified Data.Vector as V

data Network = Network
    { size :: Int
    , edges :: S.Set [Int]
    }
    deriving (Show)

net s e = Network{size = s, edges = e}

isDisjointable n
    | S.null $ edges n = size n /= 1
    | otherwise = any f [0 .. size n - 1]
  where
    f x = (/= size n) . debug $ length $ dfs r
      where
        r = net (size n) . S.deleteAt x . edges $ n

dfs n = f S.empty [0]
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

edgeSets ([0, 0] : __) = []
edgeSets ([a, b] : xs) = x : r
  where
    x = net a $ foldr S.insert S.empty [sort pair | pair <- take b xs]
    r = edgeSets . drop b $ xs

main = do
    input <- getContents
    let cases = edgeSets . filter (not . null) $ [map read . words $ x | x <- lines input]
    mapM_ (print . dfs) cases
    mapM_ (putStrLn . (\x -> if isDisjointable x then "Yes" else "No")) cases

debug x = unsafePerformIO $ do
    print x
    return x
