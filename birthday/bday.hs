#!/usr/bin/env cabal
{- cabal:
build-depends: base, containers, array
-}

import System.IO.Unsafe (unsafePerformIO)

import qualified Data.Set as S

main = do
    stdin <- getContents
    let inPairs = [(a, b) | [a, b] <- map (map read . words) . lines $ stdin] :: [(Int, Int)]
    mapM_ print $ testCases inPairs

testCases [(0, 0)] = []
testCases ((p, c) : xs) = (p, S.fromList $ take c xs) : (testCases . drop c) xs

debugS s x = unsafePerformIO $ do
    putStrLn s
    return . debug $ x

debug x = unsafePerformIO $ do
    print x
    return x
