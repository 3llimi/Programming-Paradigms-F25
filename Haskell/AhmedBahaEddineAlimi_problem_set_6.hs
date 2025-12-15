--AhmedBahaEddineAlimi - SD-01
module ProblemSet6 where

-- *******************************
-- Part 1: list / string functions
-- *******************************

-- (a) Count the number of occurrences of a Character in a String
countOccurrences :: Eq a => a -> [a] -> Int
countOccurrences _ [] = 0
countOccurrences c (x:xs)
  | c == x    = 1 + countOccurrences c xs
  | otherwise = countOccurrences c xs

-- (b) Split a list by a given separator element
splitBy :: Eq a => a -> [a] -> [[a]]
splitBy _ [] = [[]]
splitBy sep xs = splitHelper xs []
  where
    splitHelper [] accum = [reverse accum]
    splitHelper (y:ys) accum
      | y == sep  = reverse accum : splitHelper ys []
      | otherwise = splitHelper ys (y:accum)

-- (c) Convert a hexadecimal string (list of symbols) into a decimal number.
-- Accepts uppercase and lowercase hex digits 0-9, A-F, a-f.
hexToDecimal :: String -> Integer
hexToDecimal s = hexHelper s 0
  where
    hexDigit :: Char -> Integer
    hexDigit ch
      | '0' <= ch && ch <= '9' = toInteger (fromEnum ch - fromEnum '0')
      | 'A' <= ch && ch <= 'F' = toInteger (fromEnum ch - fromEnum 'A' + 10)
      | 'a' <= ch && ch <= 'f' = toInteger (fromEnum ch - fromEnum 'a' + 10)
      | otherwise = error ("hexToDecimal: invalid hex digit " ++ [ch])

    hexHelper :: String -> Integer -> Integer
    hexHelper [] acc     = acc
    hexHelper (c:cs) acc = hexHelper cs (acc * 16 + hexDigit c)

-- (d) Return the 2nd to last symbol in a list (assume list length >= 2)
secondToLast :: [a] -> a
secondToLast [] = error "secondToLast: empty list"
secondToLast [_] = error "secondToLast: list has only one element"
secondToLast [x, _] = x
secondToLast (_:xs) = secondToLast xs

-- (e) Decrement a binary number (list of digits) represented MSB-first.
-- Decrementing zero should produce zero.
decrement :: [Int] -> [Int]
decrement bits
  | allZeros bits = [0]
  | otherwise     = normalize (reverse (decrementReversed (reverse bits)))
  where
    -- Check if all bits are zero
    allZeros :: [Int] -> Bool
    allZeros [] = True
    allZeros (b:bs) = (b == 0) && allZeros bs

    -- Work from LSB (rightmost) to MSB (leftmost) by processing reversed list
    -- Returns the decremented list (still in reversed order)
    decrementReversed :: [Int] -> [Int]
    decrementReversed [] = []
    decrementReversed (1:xs) = 0 : xs  -- Found a 1: flip it to 0 and stop
    decrementReversed (0:xs) = 1 : decrementReversed xs  -- 0 with borrow becomes 1, continue borrowing

    -- Remove leading zeros but keep at least one digit
    normalize :: [Int] -> [Int]
    normalize xs = 
      let stripped = dropLeadingZeros xs
      in if null stripped then [0] else stripped

    dropLeadingZeros :: [Int] -> [Int]
    dropLeadingZeros [] = []
    dropLeadingZeros (0:ys) = dropLeadingZeros ys
    dropLeadingZeros zs = zs

-- *******************************
-- Part 2: Date utilities
-- *******************************

-- Data type definitions as specified
data Day   = Day Int    deriving (Eq, Show)
data Month = Month Int  deriving (Eq, Show)
data Year  = Year Int   deriving (Eq, Show)
data Date  = Date Day Month Year deriving (Eq, Show)

-- Helpers to extract Ints
dayToInt :: Day -> Int
dayToInt (Day d) = d

monthToInt :: Month -> Int
monthToInt (Month m) = m

yearToInt :: Year -> Int
yearToInt (Year y) = y

-- | Extract year from a date.
yearOf :: Date -> Year
yearOf (Date _ _ y) = y

-- | Extract month from a date.
monthOf :: Date -> Month
monthOf (Date _ m _) = m

-- | Extract day of the month from a date.
dayOf :: Date -> Day
dayOf (Date d _ _) = d

-- | A year is leap if it is divisible by 4 and
-- not divisible by 100 (except if it is divisible by 400).
isLeapYear :: Year -> Bool
isLeapYear (Year y) =
  (y `mod` 4 == 0 && y `mod` 100 /= 0) || (y `mod` 400 == 0)

-- | How many days are in a given month (in a given year)?
daysInMonth :: Year -> Month -> Int
daysInMonth y (Month m)
  | m == 1  = 31
  | m == 2  = if isLeapYear y then 29 else 28
  | m == 3  = 31
  | m == 4  = 30
  | m == 5  = 31
  | m == 6  = 30
  | m == 7  = 31
  | m == 8  = 31
  | m == 9  = 30
  | m == 10 = 31
  | m == 11 = 30
  | m == 12 = 31
  | otherwise = error "daysInMonth: invalid month"

-- | Add some number of years (can be positive, negative, or zero) to a given date
-- to produce a new valid date.
addYears :: Int -> Date -> Date
addYears n (Date (Day d) (Month m) (Year y)) =
  let newY = Year (y + n)
      maxDay = daysInMonth newY (Month m)
      newD = Day (if d > maxDay then maxDay else d)
  in Date newD (Month m) newY

-- | Add some number of months (can be positive, negative, or zero) to a given date
-- to produce a new valid date.
addMonths :: Int -> Date -> Date
addMonths n (Date (Day d) (Month m) (Year y)) =
  let totalMonths = (y * 12) + (m - 1) + n
      newY = Year (totalMonths `div` 12)
      newM = Month ((totalMonths `mod` 12) + 1)
      maxDay = daysInMonth newY newM
      newD = Day (if d > maxDay then maxDay else d)
  in Date newD newM newY

-- | Add some number of days (can be positive, negative, or zero) to a given date
-- to produce a new valid date.
addDays :: Int -> Date -> Date
addDays 0 date = date
addDays n date
  | n > 0     = addDays (n - 1) (nextDay date)
  | otherwise = addDays (n + 1) (prevDay date)

-- Move date forward by one day
nextDay :: Date -> Date
nextDay (Date (Day d) (Month m) (Year y)) =
  let currentYear = Year y
      currentMonth = Month m
      dim = daysInMonth currentYear currentMonth
  in if d < dim
        then Date (Day (d + 1)) currentMonth currentYear
        else -- Move to next month
          let totalMonths = y * 12 + m
              newY = Year (totalMonths `div` 12)
              newM = Month ((totalMonths `mod` 12) + 1)
          in Date (Day 1) newM newY

-- Move date backward by one day
prevDay :: Date -> Date
prevDay (Date (Day d) (Month m) (Year y)) =
  if d > 1
    then Date (Day (d - 1)) (Month m) (Year y)
    else -- Move to previous month
      let totalMonths = y * 12 + (m - 1) - 1
          newY = Year (totalMonths `div` 12)
          newM = Month ((totalMonths `mod` 12) + 1)
          lastDay = daysInMonth newY newM
      in Date (Day lastDay) newM newY
