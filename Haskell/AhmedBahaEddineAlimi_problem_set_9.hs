-- AhmedBahaEddineAlimi - SD-01
-- Week 9 Problem Set

-- ============================================================================
-- Problem 1: List Functions
-- ============================================================================

-- 1(a): hasAtLeast - checks whether a list has at least n elements
hasAtLeast :: Int -> [a] -> Bool
hasAtLeast n xs 
  | n <= 0    = True
  | otherwise = case xs of
      []      -> False
      (_:xs') -> hasAtLeast (n - 1) xs'

-- 1(b): merge - merges two sorted lists
merge :: [Int] -> [Int] -> [Int]
merge [] ys = ys
merge xs [] = xs
merge (x:xs) (y:ys)
  | x <= y    = x : merge xs (y:ys)
  | otherwise = y : merge (x:xs) ys

-- 1(c): mergePairs - merges two sorted lists of tuples (key is first component)
mergePairs :: [(Int, a)] -> [(Int, a)] -> [(Int, a)]
mergePairs [] ys = ys
mergePairs xs [] = xs
mergePairs ((k1,v1):xs) ((k2,v2):ys)
  | k1 <= k2  = (k1,v1) : mergePairs xs ((k2,v2):ys)
  | otherwise = (k2,v2) : mergePairs ((k1,v1):xs) ys

-- 1(d): mergeOn - merges two sorted lists using a given function to extract keys
mergeOn :: (a -> Int) -> [a] -> [a] -> [a]
mergeOn _ [] ys = ys
mergeOn _ xs [] = xs
mergeOn f (x:xs) (y:ys)
  | f x <= f y = x : mergeOn f xs (y:ys)
  | otherwise  = y : mergeOn f (x:xs) ys

-- 1(e): separateBy - puts a separator between every two elements in a list
separateBy :: a -> [a] -> [a]
separateBy _ []       = []
separateBy _ [x]      = [x]
separateBy sep (x:xs) = x : sep : separateBy sep xs

-- 1(f): maxAscPrefix - splits a list into maximal ascending prefix and rest
maxAscPrefix :: Ord a => [a] -> ([a], [a])
maxAscPrefix []        = ([], [])
maxAscPrefix [x]       = ([x], [])
maxAscPrefix (x:y:xs)
  | x < y     = let (prefix, rest) = maxAscPrefix (y:xs)
                in (x:prefix, rest)
  | otherwise = ([x], y:xs)

-- 1(g): groupAsc - groups consecutive elements in ascending subsequences
groupAsc :: Ord a => [a] -> [[a]]
groupAsc [] = []
groupAsc xs = let (pref, rest) = maxAscPrefix xs
              in pref : groupAsc rest

-- ============================================================================
-- Problem 2: Infinite Lists
-- ============================================================================

-- 2(a): palindromicNumbers - infinite list of palindromic numbers
palindromicNumbers :: [Integer]
palindromicNumbers = filter isPalindromic [0..]
  where
    isPalindromic n = let s = show n in s == reverse s

-- 2(b): pairs - diagonal enumeration
pairs :: [a] -> [b] -> [(a, b)]
pairs [] _ = []
pairs _ [] = []
pairs xs ys = go 1 xs ys
  where
    go n xxs yys =
      let xs_n = take n xxs
          ys_n = take n yys
      in if length xs_n < n || length ys_n < n
         then [] 
         else let top_edge = [(x, last ys_n) | x <- init xs_n]
                  left_edge = [(last xs_n, y) | y <- ys_n]
              in top_edge ++ left_edge ++ go (n+1) xxs yys



-- 2(c): pairsWith - maps a function over the diagonalized pairs
pairsWith :: (a -> b -> c) -> [a] -> [b] -> [c]
pairsWith f xs ys = [f x y | (x, y) <- pairs xs ys]