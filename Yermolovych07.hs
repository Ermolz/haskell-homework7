{-# OPTIONS_GHC -Wall #-}
module Yermolovych07 where

data SuffixTree = Leaf Int | Node [(String, SuffixTree)] 
                deriving (Eq, Ord, Show)

-------------
insertSorted :: Ord a => a -> [a] -> [a]
insertSorted x [] = [x]
insertSorted x (y:ys)
  | x <= y    = x : y : ys
  | otherwise = y : insertSorted x ys

sortList :: Ord a => [a] -> [a]
sortList = foldr insertSorted []

indicesUnsorted :: SuffixTree -> [Int]
indicesUnsorted (Leaf i)      = [i]
indicesUnsorted (Node edges)  = concatMap (indicesUnsorted . snd) edges

maxByLen :: [String] -> String
maxByLen []     = ""
maxByLen (x:xs) = foldl
  (\best s -> if length s > length best then s else best)
  x xs

-- Задача 1 ------------------------------------
isPrefix :: String -> String -> Bool
isPrefix [] _          = True
isPrefix _  []         = False
isPrefix (x:xs) (y:ys) = x == y && isPrefix xs ys

-- Задача 2 -----------------------------------------
partition :: Eq a => [a] -> [a] -> ([a], [a], [a])
partition [] ys = ([], [], ys)
partition xs [] = ([], xs, [])
partition (x:xs) (y:ys)
  | x == y    = let (p, xs', ys') = partition xs ys
                in  (x:p, xs', ys')
  | otherwise = ([], x:xs, y:ys)

-- Задача 3 -----------------------------------------
suffixes :: [a] -> [[a]]
suffixes []         = []
suffixes xs@(_:ys)  = xs : suffixes ys

-- Задача 4 -----------------------------------------
isSubstring :: String -> String -> Bool
isSubstring s t = any (isPrefix s) (suffixes t)

-- Задача 5 -----------------------------------------
findSubstrings :: String -> String -> [Int]
findSubstrings s t =
  [ i
  | (suf, i) <- zip (suffixes t) [0..]
  , isPrefix s suf
  ]

-- Задача 6 -----------------------------------------
getIndices :: SuffixTree -> [Int]
getIndices = sortList . indicesUnsorted

-- Задача 7 -----------------------------------------
findSubstrings' :: String -> SuffixTree -> [Int]
findSubstrings' _ (Leaf _)      = []
findSubstrings' s (Node edges)  =
  sortList . concat $
    [ searchEdge s edge | edge <- edges ]
  where
    searchEdge :: String -> (String, SuffixTree) -> [Int]
    searchEdge pat (lbl, subtree)
      | isPrefix pat lbl = getIndices subtree
      | isPrefix lbl pat =
          let rest = drop (length lbl) pat
          in  findSubstrings' rest subtree
      | otherwise        = []

-- Задача 8 -----------------------------------------
insert :: (String, Int) -> SuffixTree -> SuffixTree
insert sn (Leaf i)    = insert sn (Node [("", Leaf i)])
insert (s, n) (Node edges) = Node (ins s n edges)
  where
    ins :: String -> Int -> [(String, SuffixTree)] -> [(String, SuffixTree)]
    ins suf idx [] = [(suf, Leaf idx)]
    ins suf idx ((a,t):xs) =
      let (p, sufRest, aRest) = partition suf a
      in  if null p
            then (a,t) : ins suf idx xs
          else if p == a
            then (a, insert (sufRest, idx) t) : xs
            else
              let newNode = Node
                    [ (aRest, t)
                    , (sufRest, Leaf idx)
                    ]
              in  (p, newNode) : xs

-- Ця функція задана
buildTree :: String -> SuffixTree 
buildTree s
  = foldl (flip insert) (Node []) (zip (suffixes s) [0..])

-- Задача 9 -----------------------------------------
longestRepeatedSubstring :: SuffixTree -> String
longestRepeatedSubstring = go ""
  where
    go :: String -> SuffixTree -> String
    go _    (Leaf _)        = ""
    go pref (Node edges)    =
      let here =
            if length (indicesUnsorted (Node edges)) >= 2
               then pref
               else ""
          children =
            [ go (pref ++ lbl) subtree
            | (lbl, subtree) <- edges
            ]
      in  maxByLen (here : children)


-------------------------------------------------------
-- Приклади рядків і суфіксних дерев..

s1 :: String
s1 = "banana"

s2 :: String
s2  = "mississippi"

t1 :: SuffixTree
t1 = Node [("banana", Leaf 0), 
          ("a", Node [("na", Node [("na", Leaf 1), 
                                   ("", Leaf 3)]), 
                     ("", Leaf 5)]), 
          ("na", Node [("na", Leaf 2), 
                       ("", Leaf 4)])]

t2 :: SuffixTree
t2 = Node [("mississippi", Leaf 0), 
          ("i", Node [("ssi", Node [("ssippi", Leaf 1), 
                                    ("ppi", Leaf 4)]), 
                      ("ppi", Leaf 7), 
                      ("", Leaf 10)]), 
          ("s", Node [("si", Node [("ssippi", Leaf 2), 
                                   ("ppi", Leaf 5)]), 
                      ("i", Node [("ssippi", Leaf 3), 
                                  ("ppi", Leaf 6)])]), 
          ("p", Node [("pi", Leaf 8), 
                      ("i", Leaf 9)])]