--AhmedBahaEddineAlimi - SD-01

import Control.Monad (liftM)
import Data.Char (toLower, isAlphaNum, isPunctuation)

-- ============================================================================
-- Problem 1: Type Inference for secret and p
-- ============================================================================
{-
Given program:
  secret g n
    | n <= 0 = return []
    | otherwise = do
      s <- liftM reverse getLine
      x <- sequence (g s)
      case p x of
        Nothing -> secret g (n - 1)
        Just y -> y

Justification:

From `return []`, the function works in a monad, so result type is `m [a]` for some type a.

`n <= 0` implies n :: Int (or any type in both Ord and Num).

`getLine :: IO String`, and `liftM reverse getLine :: IO String`, so s :: String.

Since `sequence :: Monad m => [m a] -> m [a]`, and we call `sequence (g s)`, we know that `g s :: [m a]` for some type a.

Therefore, g :: String -> [m a], and x :: [a].
`p x` returns `Maybe something`. Looking at the case statement:
  - Nothing -> secret g (n - 1)  -- recursively retry
  - Just y -> y                   -- return y directly

Since the overall return type must be `m [a]` (to match line 4: `return []`), and we return `y` directly (not `return y`), then y must already have type `m [a]`.

Therefore: p :: [a] -> Maybe (m [a])

Final answer:
  secret :: Monad m => (String -> [m a]) -> Int -> m [a]
  p      :: [a] -> Maybe (m [a])
-}

-- ============================================================================
-- Problem 2: smileyEcho
-- ============================================================================

smileyEcho :: IO ()
smileyEcho = do
  input <- getLine
  putStrLn (processInput input)
  smileyEcho

processInput :: String -> String
processInput input = process (map convertChar input)
  where
    convertChar c
      | isPunctuation c = ')'
      | isAlphaNum c = toLower c
      | c == ' ' = ' ' 
      | otherwise = '\0'
    
    process [] = []
    process (c:cs)
      | c == '\0' = process cs
      | c == ')' = c : process (dropSpacesBeforeSmiley cs)
      | otherwise = c : process cs
    
    dropSpacesBeforeSmiley [] = []
    dropSpacesBeforeSmiley (x:xs)
      | x == ' ' = case dropWhile (== ' ') xs of
                     (')':rest) -> dropSpacesBeforeSmiley (')':rest)
                     remaining -> x : process xs
      | otherwise = x : process xs

-- ============================================================================
-- Problem 3: IO Functions
-- ============================================================================

-- 3(a): continueIO - run a program forever, asking to continue after each iteration
continueIO :: IO a -> IO ()
continueIO action = do
  _ <- action
  putStr "Continue? [Y/n] "
  response <- getLine
  if response == "n"
    then return ()
    else continueIO action

-- 3(b): debugIO - run a program only in debug mode
data Mode = Debug | Normal | Silent

debugIO :: Mode -> IO () -> IO ()
debugIO Debug action = action
debugIO _ _ = return ()

-- 3(c): maybeIO - run a program if there is one
maybeIO :: Maybe (IO a) -> IO (Maybe a)
maybeIO Nothing = return Nothing
maybeIO (Just action) = do
  result <- action
  return (Just result)

-- 3(d): sequenceResultIO - run programs and collect successful results
data Result a = Success a | Failure String

sequenceResultIO :: [IO (Result a)] -> IO [a]
sequenceResultIO [] = return []
sequenceResultIO (action:rest) = do
  result <- action
  restResults <- sequenceResultIO rest
  case result of
    Success a -> return (a : restResults)
    Failure _ -> return restResults

-- 3(e): untilStopIO - apply function until Stop is received
data Step a = Stop | Next a

untilStopIO :: (a -> IO (Step a)) -> a -> IO ()
untilStopIO f initial = do
  step <- f initial
  case step of
    Stop -> return ()
    Next nextVal -> untilStopIO f nextVal

-- 3(f): forStateIO_ - fold over list with stateful IO operations
forStateIO_ :: s -> [a] -> (s -> a -> IO s) -> IO s
forStateIO_ state [] _ = return state
forStateIO_ state (x:xs) f = do
  newState <- f state x
  forStateIO_ newState xs f

-- helper function for forStateIO_ Example
printConsLength :: Int -> String -> IO Int
printConsLength totalLength s = do
  let n = length s
      newTotalLength = totalLength + n
  putStrLn ("adding " ++ show s
    ++ " (total length = " ++ show newTotalLength ++ ")")
  return newTotalLength

-- ============================================================================
-- Problem 4: iforIO
-- ============================================================================

-- iforIO runs an IO action for each element and its index, collecting results
iforIO :: [a] -> (Int -> a -> IO b) -> IO [b]
iforIO xs f = go 0 xs
  where
    go _ [] = return []
    go i (x:xs) = do
      result <- f i x
      rest <- go (i + 1) xs
      return (result : rest)

-- The Problem Set Example
example :: IO [(Int, Char)]
example = do
  results <- iforIO [1, 2] (\i n ->
    iforIO "ab" (\j c -> do
      print ((i, j), replicate n c)
      return (n, c)))
  return (concat results)