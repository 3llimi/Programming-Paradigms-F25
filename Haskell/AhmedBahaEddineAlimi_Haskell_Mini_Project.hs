-- AhmedBahaEddineAlimi - SD-01
-- Haskell Mini-Project


-- ============================================================================
-- PART 2.1: Forward Mode Automatic Differentiation
-- ============================================================================


-- | Core data type for forward mode AD
-- Stores both a function value and its derivative at a point
data Forward a = Forward a a
  deriving (Show)


-- | Lift a scalar value to the Forward type with derivative = 1
lift :: Num a => a -> Forward a
lift x = Forward x 1


-- ============================================================================
-- EXERCISE 2.1.1: Example function with derivative
-- ============================================================================


-- | Compute g(y) = (y - 1)^2 + 1 with its derivative
-- g'(y) = 2(y - 1)
example_g :: Num a => Forward a -> Forward a
example_g (Forward y y') = 
  let f_y = (y - 1)^2 + 1
      f_prime_y = 2 * (y - 1)
  in Forward f_y (f_prime_y * y')


-- | Example function f(y) = y * sin(y) with derivative f'(y) = y * cos(y) + sin(y)
example_f :: Floating a => Forward a -> Forward a
example_f (Forward y y') = Forward (y * sin y) ((y * cos y + sin y) * y')


-- ============================================================================
-- EXERCISE 2.1.2: Constant and linear transformations
-- ============================================================================


-- | Constant function
constant :: Num a => a -> Forward a
constant c = Forward c 0


-- | Constant function (ignores input)
constantF :: Num a => a -> Forward a -> Forward a
constantF c _ = Forward c 0


-- | Linear transformation: f(y) = ay + b
linear :: Num a => a -> a -> Forward a -> Forward a
linear a b (Forward y y') = Forward (a * y + b) (a * y')


-- ============================================================================
-- EXERCISE 2.1.3: Extract derivative at a point
-- ============================================================================


-- | Compute the derivative of a differentiable function at a point
diff :: Num a => (Forward a -> Forward a) -> a -> a
diff f x = 
  let Forward _ f' = f (lift x)
  in f'


-- ============================================================================
-- EXERCISE 2.1.4: Arithmetic operations on Forward values
-- ============================================================================


-- | Addition of differentiable functions
plusF :: Num a => Forward a -> Forward a -> Forward a
plusF (Forward f f') (Forward g g') = Forward (f + g) (f' + g')


-- | Multiplication of differentiable functions (product rule)
timesF :: Num a => Forward a -> Forward a -> Forward a
timesF (Forward f f') (Forward g g') = Forward (f * g) (f' * g + f * g')


-- | Negation of a differentiable function
negateF :: Num a => Forward a -> Forward a
negateF (Forward f f') = Forward (-f) (-f')


-- | Absolute value
absoluteF :: Num a => Forward a -> Forward a
absoluteF (Forward f f') = Forward (abs f) (signum f * f')


-- | Sign function
signumF :: Num a => Forward a -> Forward a
signumF (Forward f f') = Forward (signum f) 0


-- | Reciprocal (1/x)
recipF :: Fractional a => Forward a -> Forward a
recipF (Forward f f') = Forward (recip f) (-f' / (f * f))


-- Type class instances to overload operators
instance Num a => Num (Forward a) where
  fromInteger n = constant (fromInteger n)
  (+) = plusF
  (*) = timesF
  negate = negateF
  abs = absoluteF
  signum = signumF


instance Fractional a => Fractional (Forward a) where
  fromRational x = constant (fromRational x)
  recip = recipF


-- ============================================================================
-- EXERCISE 2.1.5: Floating point operations
-- ============================================================================


-- | Exponential function
expF :: Floating a => Forward a -> Forward a
expF (Forward f f') = Forward (exp f) (exp f * f')


-- | Natural logarithm
logF :: Floating a => Forward a -> Forward a
logF (Forward f f') = Forward (log f) (f' / f)


-- | Sine function
sinF :: Floating a => Forward a -> Forward a
sinF (Forward f f') = Forward (sin f) (cos f * f')


-- | Cosine function
cosF :: Floating a => Forward a -> Forward a
cosF (Forward f f') = Forward (cos f) (-sin f * f')


-- | Arcsine function
asinF :: Floating a => Forward a -> Forward a
asinF (Forward f f') = Forward (asin f) (f' / sqrt (1 - f * f))


-- | Arccosine function
acosF :: Floating a => Forward a -> Forward a
acosF (Forward f f') = Forward (acos f) (-f' / sqrt (1 - f * f))


-- | Arctangent function
atanF :: Floating a => Forward a -> Forward a
atanF (Forward f f') = Forward (atan f) (f' / (1 + f * f))


-- Floating point instance
instance Floating a => Floating (Forward a) where
  pi = constant pi
  exp = expF
  log = logF
  sin = sinF
  cos = cosF
  asin = asinF
  acos = acosF
  atan = atanF
  sinh (Forward f f') = Forward (sinh f) (cosh f * f')
  cosh (Forward f f') = Forward (cosh f) (sinh f * f')
  tanh (Forward f f') = Forward (tanh f) ((1 - tanh f * tanh f) * f')
  asinh (Forward f f') = Forward (asinh f) (f' / sqrt (f * f + 1))
  acosh (Forward f f') = Forward (acosh f) (f' / sqrt (f * f - 1))
  atanh (Forward f f') = Forward (atanh f) (f' / (1 - f * f))
  sqrt (Forward f f') = Forward (sqrt f) (f' / (2 * sqrt f))
  (**) u v = exp (v * log u)


-- ============================================================================
-- EXERCISE 2.1.6: THEORY OF HIGHER-ORDER DERIVATIVES
-- ============================================================================


{- EXPLANATION:

The key idea is that we can compute higher-order derivatives by passing the
diff function to itself. This works because of Haskell's polymorphic types.

1. HOW IT WORKS WITH POLYMORPHISM:

   Consider f(x) = x * sin(x). To compute diff f x:
   
   - diff expects a function of type (Forward a -> Forward a)
   - But f only has type (Double -> Double)
   - Haskell's type system allows f to be used polymorphically!
   - So f automatically becomes (Forward Double -> Forward Double)
   - because all the operations in f (*, sin) work on Forward types too
   
   For the second derivative diff (diff f) x:
   - (diff f) has type (Double -> Double)
   - We pass it to diff again
   - Now (diff f) gets polymorphically lifted to (Forward Double -> Forward Double)
   - This computes the derivative of the derivative!
   
   And this pattern just keeps going for third derivatives, fourth, etc.
   Each layer wraps everything in Forward.


2. CHECKING THE FIRST DERIVATIVE:

   f x = x * sin x
   
   We expand diff f x step by step:
   
   diff f x
   = extract derivative from f (lift x)
   = extract derivative from f (Forward x 1)
   = extract derivative from (Forward x 1) * sin(Forward x 1)
   
   Apply product rule:
   (Forward x 1) * sin(Forward x 1)
   = (Forward x 1) * (Forward (sin x) (cos x * 1))
   = Forward (x * sin x) (1 * sin x + x * cos x)
   
   So diff f x = sin x + x * cos x ✓


3. CHECKING THE SECOND DERIVATIVE:

   Now g(x) = sin x + x * cos x (this is diff f)
   
   diff g x = derivative of (sin x + x * cos x)
   
   Break it into parts:
   - derivative of sin x is cos x
   - derivative of (x * cos x):
     Using product rule: (1)(cos x) + (x)(-sin x) = cos x - x * sin x
   
   Add them:
   d/dx [sin x + x * cos x] = cos x + cos x - x * sin x
                             = 2 * cos x - x * sin x ✓

-}


-- ============================================================================
-- EXERCISE 2.1.7: Newton's Method
-- ============================================================================


-- | Newton's method for finding zeros: x_{n+1} = x_n - f(x_n) / f'(x_n)
newton :: Floating a => (Forward a -> Forward a) -> a -> [a]
newton f x0 = iterate step x0
  where
    step x = 
      let Forward fx fx' = f (lift x)
      in x - fx / fx'


-- ============================================================================
-- EXERCISE 2.1.8: Solving Equations
-- ============================================================================


-- | Equation data type: a :=: b represents a = b
data Equation a = a :=: a
infix 1 :=:


-- | Solve an equation using Newton's method with adaptive parameters
solve :: (Ord a, Floating a) => (Forward a -> Equation (Forward a)) -> Maybe a
solve eqn = go 0.2025 1000 1e-3
  where
    go curr 0 _ = Nothing
    go curr remaining tol =
      let Forward lhs lhs' :=: Forward rhs rhs' = eqn (lift curr)
          f_val = lhs - rhs
          f_deriv = lhs' - rhs'
          next = curr - f_val / f_deriv
      in if abs (next - curr) < tol
            then Just next
            else go next (remaining - 1) tol


-- ============================================================================
-- PART 2.2: Vectors, Gradients, and Gradient Descent
-- ============================================================================


-- | 2D vector type
data V2 a = V2 a a
  deriving (Show)


-- ============================================================================
-- EXERCISE 2.2.1: Vector operations
-- ============================================================================


-- | Scale a vector by a scalar
scaleV2 :: Num a => a -> V2 a -> V2 a
scaleV2 s (V2 x y) = V2 (s * x) (s * y)


-- | Add two vectors
addV2 :: Num a => V2 a -> V2 a -> V2 a
addV2 (V2 x1 y1) (V2 x2 y2) = V2 (x1 + x2) (y1 + y2)


-- | Negate a vector
negateV2 :: Num a => V2 a -> V2 a
negateV2 (V2 x y) = V2 (-x) (-y)


-- | Length of a vector
lengthV2 :: Floating a => V2 a -> a
lengthV2 (V2 x y) = sqrt (x * x + y * y)


-- Helper function to map over vector components
mapV2 :: (a -> b) -> V2 a -> V2 b
mapV2 f (V2 x y) = V2 (f x) (f y)


-- ============================================================================
-- EXERCISE 2.2.2: Partial Derivatives
-- ============================================================================

-- | Example function for testing partial derivatives
-- h(x, y) = x^2 + x * y^2
-- ∂h/∂x = 2x + y^2
-- ∂h/∂y = 2xy
example_h :: Num a => V2 a -> a
example_h (V2 x y) = x^2 + x * y^2

-- | Lift vector component-wise for differentiation w.r.t. x
dx :: Num a => V2 a -> V2 (Forward a)
dx (V2 x y) = V2 (lift x) (constant y)


-- | Lift vector component-wise for differentiation w.r.t. y
dy :: Num a => V2 a -> V2 (Forward a)
dy (V2 x y) = V2 (constant x) (lift y)


-- | Compute partial derivative in a given direction
pdiff :: Num a
      => (V2 a -> V2 (Forward a))
      -> (V2 (Forward a) -> Forward a)
      -> V2 a
      -> a
pdiff direction f v = 
  let Forward _ deriv = f (direction v)
  in deriv


-- ============================================================================
-- EXERCISE 2.2.3: Gradient
-- ============================================================================


-- | Compute the gradient vector (partial derivatives in all directions)
grad :: Num a => (V2 (Forward a) -> Forward a) -> V2 a -> V2 a
grad f v = V2 (pdiff dx f v) (pdiff dy f v)


-- ============================================================================
-- EXERCISE 2.2.4: Naive Gradient Descent (fixed learning rate)
-- ============================================================================


-- | Naive gradient descent with fixed learning rate γ
naiveGradientDescent :: Floating a => a -> (V2 (Forward a) -> Forward a) -> V2 a -> [V2 a]
naiveGradientDescent gamma f v0 = iterate step v0
  where
    step v = 
      let g = grad f v
      in addV2 v (scaleV2 (-gamma) g)


-- ============================================================================
-- EXERCISE 2.2.5: Backtracking Line Search
-- ============================================================================


-- | Backtracking line search using Armijo-Goldstein test
-- Finds appropriate step size γ for gradient descent
backtrackingLineSearch :: (Floating a, Ord a)
                       => a
                       -> (V2 (Forward a) -> Forward a)
                       -> V2 a
                       -> a
                       -> a
backtrackingLineSearch c f v gamma = search gamma
  where
    Forward fv _ = f (mapV2 lift v)
    g = grad f v
    d = negateV2 g
    gNorm = lengthV2 g
    
    search gamma'
      | gamma' < 1e-16 = gamma'
      | otherwise =
          let v_new = addV2 v (scaleV2 gamma' d)
              Forward fv_new _ = f (mapV2 lift v_new)
          in if fv_new <= fv - c * gamma' * gNorm * gNorm
             then gamma'
             else search (gamma' / 2)


-- ============================================================================
-- EXERCISE 2.2.6: Adaptive Gradient Descent (with line search)
-- ============================================================================


-- | Gradient descent with adaptive learning rate via backtracking line search
gradientDescent :: (Floating a, Ord a) => a -> (V2 (Forward a) -> Forward a) -> V2 a -> [V2 a]
gradientDescent gamma0 f v0 = map fst $ iterate step (v0, gamma0)
  where
    step (v, gamma) = 
      let gamma_next = backtrackingLineSearch 0.5 f v gamma
          g = grad f v
          v_next = addV2 v (scaleV2 (-gamma_next) g)
      in (v_next, 2 * gamma_next)
