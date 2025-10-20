{-# OPTIONS_GHC -Wall #-}
module C07SuffixTree where

import Control.Exception (assert)
import Yermolovych07

check :: String -> Bool -> IO ()
check name cond = do
    putStrLn (name ++ ": " ++ if cond then "OK" else "FAIL")
    assert cond (return ())

buildTreeTest :: String -> SuffixTree
buildTreeTest s =
    foldl (flip insert) (Node []) (zip (suffixes s) [0..])

runTests :: IO ()
runTests = do
    putStrLn "=== Tests for Yermolovych07 ==="

    -- isPrefix
    check "isPrefix 1" (isPrefix "" "" )
    check "isPrefix 2" (isPrefix "" "abc")
    check "isPrefix 3" (isPrefix "ban" "banana")
    check "isPrefix 4" (not (isPrefix "ana" "banana"))

    -- partition
    check "partition 1" (partition "abc" "abd" == ("ab","c","d"))
    check "partition 2" (partition "abc" "xyz" == ("","abc","xyz"))
    check "partition 3" (partition "" "abc"   == ("","","abc"))
    check "partition 4" (partition "abc" ""   == ("","abc",""))

    -- suffixes
    check "suffixes 1" (suffixes ("abc" :: String) == ["abc","bc","c"])
    check "suffixes 2" (suffixes ([] :: [Int]) == [])

    -- isSubstring
    check "isSubstring 1" (isSubstring "ana"  s1)
    check "isSubstring 2" (isSubstring "issi" s2)
    check "isSubstring 3" (not (isSubstring "abc" s1))

    -- findSubstrings
    check "findSubstrings 1" (findSubstrings "ana"  s1 == [1,3])
    check "findSubstrings 2" (findSubstrings "issi" s2 == [1,4])
    check "findSubstrings 3" (findSubstrings "abc"  s1 == [])

    -- getIndices
    check "getIndices t1" (getIndices t1 == [0..5])
    check "getIndices t2" (getIndices t2 == [0..10])

    -- findSubstrings
    check "findSubstrings' t1" (findSubstrings' "ana"  t1 == [1,3])
    check "findSubstrings' t2" (findSubstrings' "issi" t2 == [1,4])
    check "findSubstrings' none" (findSubstrings' "abc" t1 == [])

    -- insert + buildTree
    check "buildTree banana"      (buildTreeTest s1 == t1)
    check "buildTree mississippi" (buildTreeTest s2 == t2)

    -- longestRepeatedSubstring
    check "longestRepeatedSubstring t1" (longestRepeatedSubstring t1 == "ana")
    check "longestRepeatedSubstring t2" (longestRepeatedSubstring t2 == "issi")

    putStrLn "=== All asserts pass successful ==="

main :: IO ()
main = runTests
