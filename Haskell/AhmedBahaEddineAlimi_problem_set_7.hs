--AhmedBahaEddineAlimi - SD-01

type Name = String
data Grade = A | B | C | D
type Subject = String
data Student = Student Name [(Subject, Grade)]
data Point3D = Point3D Double Double Double

data TraceFind a
  = Found [String] a
  | NotFound
  deriving (Show)

dup f x = f x x
dip f x = f x (f x x)
twice f x = f (f x)

-- ============================================================================
-- Problem 1: Specify the types of dup, dip, and twice
-- ============================================================================

{-
dup :: (a -> a -> b) -> a -> b
  - f must take two arguments of the same type and return b
  - x is that type
  - result is b

dip :: (a -> b -> c) -> a -> c
  - f takes two arguments: first of type a, second of type b
  - x is type a
  - f x has type (b -> c)
  - f x x requires x :: b, so a = b
  - Therefore: dip :: (a -> a -> b) -> a -> b

twice :: (a -> a) -> a -> a
  - f must take type a and return type a (to be applied twice)
  - x is type a
  - result is type a
-}

-- ============================================================================
-- Problem 2: Infer types or identify type errors
-- ============================================================================

{-
(a) dup Point3D
    dup :: (a -> a -> b) -> a -> b
    Point3D :: Double -> Double -> Double -> Point3D
    
    We need: Point3D :: a -> a -> b
    Point3D takes 3 Doubles, but dup expects a function taking 2 args
    TYPE ERROR: Point3D needs 3 arguments, but dup supplies only 2

(b) dup (dup (++)) "hello"
    (++) :: [a] -> [a] -> [a]
    dup (++) :: [a] -> [a]
      - dup :: (b -> b -> c) -> b -> c
      - (++) :: [a] -> [a] -> [a], so b = [a], c = [a]
      - dup (++) :: [a] -> [a]
    
    dup (dup (++)) :: [a] -> [a]
      - outer dup :: (d -> d -> e) -> d -> e
      - dup (++) :: [a] -> [a], so d = [a], e = [a]
      - dup (dup (++)) :: [a] -> [a]
    
    dup (dup (++)) "hello" :: [Char]
      - "hello" :: [Char], so a = Char
      - Result: [Char] or String

(c) dip dip
    dip :: (a -> a -> b) -> a -> b
    
    When applying dip to itself:
    - First dip :: (α -> α -> β) -> α -> β
    - Second dip :: (a -> a -> b) -> a -> b
    
    Unifying (α -> α -> β) with (a -> a -> b) -> a -> b:
    - α = (a -> a -> b)
    - β = a -> b
    
    Result type: α -> β = (a -> a -> b) -> a -> b
    
    Type: dip dip :: (a -> a -> b) -> a -> b

(d) twice dip
    twice :: (a -> a) -> a -> a
    dip :: (b -> b -> c) -> b -> c
    
    We need dip :: a -> a
    dip :: (b -> b -> c) -> b -> c
    So a = (b -> b -> c) -> b -> c
    
    Type: twice dip :: ((b -> b -> c) -> b -> c) -> ((b -> b -> c) -> b -> c)

(e) twice twice twice
    twice :: (a -> a) -> a -> a
    
    twice twice :: (a -> a) -> (a -> a)
      - outer twice :: (b -> b) -> b -> b
      - inner twice :: (a -> a) -> a -> a
      - so b = (a -> a), result is (a -> a) -> (a -> a)
    
    (twice twice) twice :: (a -> a) -> (a -> a)
      - twice twice :: (c -> c) -> (c -> c)
      - twice :: (a -> a) -> a -> a
      - so c = (a -> a)
      - Result: twice twice twice :: (a -> a) -> (a -> a)
-}

-- ============================================================================
-- Problem 3: studentsWithoutCs
-- ============================================================================

studentsWithoutCs :: [Student] -> [Name]
studentsWithoutCs [] = []
studentsWithoutCs (Student name grades : rest) =
  if hasNoC grades
    then name : studentsWithoutCs rest
    else studentsWithoutCs rest
  where
    hasNoC :: [(Subject, Grade)] -> Bool
    hasNoC [] = True
    hasNoC ((_, grade) : gs) = not (isC grade) && hasNoC gs
    
    isC :: Grade -> Bool
    isC C = True
    isC A = False
    isC B = False
    isC D = False

-- ============================================================================
-- Problem 4: Implement functions
-- ============================================================================

-- 4(a) lookupName
lookupName :: (Name -> Bool) -> [(Name, a)] -> TraceFind a
lookupName _ [] = NotFound
lookupName predicate ((name, value) : rest) =
  if predicate name
    then Found ["select " ++ name] value
    else case lookupName predicate rest of
           Found traces result -> Found (("skip " ++ name) : traces) result
           NotFound -> NotFound

-- 4(b) produceAll
produceAll :: (a -> TraceFind a) -> a -> [a]
produceAll f initial = go initial
  where
    go current = case f current of
                   Found _ next -> current : go next
                   NotFound -> [current]

-- 4(c) produceAllTrace
produceAllTrace :: (a -> TraceFind a) -> a -> TraceFind [a]
produceAllTrace f = go
  where
    go x = case f x of
      NotFound -> Found [] []
      Found traces next -> 
        let Found restTraces restValues = go next
        in Found (traces ++ restTraces) (next : restValues)

-- 4(d) findAndApply
findAndApply :: TraceFind (a -> b) -> TraceFind a -> TraceFind b
findAndApply NotFound _ = NotFound
findAndApply _ NotFound = NotFound
findAndApply (Found traces1 func) (Found traces2 arg) =
  Found (traces1 ++ traces2) (func arg)

-- ============================================================================
-- Test Data and Examples
-- ============================================================================

ages :: [(Name, Int)]
ages = [("John", 21), ("Jack", 23), ("Jane", 22), ("Jenny", 21)]

fizzbuzz :: Integer -> TraceFind Integer
fizzbuzz n
  | fizz && buzz = Found ["fizzbuzz"] m
  | fizz = Found ["fizz"] m
  | buzz = Found ["buzz"] m
  | otherwise = fizzbuzz m
  where
    m = n + 1
    fizz = m `mod` 3 == 0
    buzz = m `mod` 5 == 0

operators :: [(Name, Int -> Int)]
operators = [("inc", (+1)), ("double", (*2))]

constants :: [(Name, Int)]
constants = [("x", 3), ("y", 4), ("z", 7)]

-- Test cases
testStudents :: [Student]
testStudents = 
  [ Student "Jack" [("ITP", C), ("DSA", B)]
  , Student "Jane" [("ITP", B), ("DSA", A)] ]
