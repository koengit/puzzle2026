module Main where

import Prelude hiding ( tail )
import qualified Prelude
import Test.QuickCheck

-----------------------------------------------------------------------
-- Seq

data Seq a
  = Empty
  | Unit a
  | Seq a :++: Seq a
 deriving ( Eq, Show )

empty :: Seq a
empty = Empty

unit :: a -> Seq a
unit x = Unit x

(+++) :: Seq a -> Seq a -> Seq a
Empty +++ q     = q
p     +++ Empty = p
p     +++ q     = p :++: q

tail :: Seq a -> Seq a
tail (Unit _)        = Empty
tail (Unit _  :++:r) = r
tail ((p:++:q):++:r) = tail (p:++:(q:++:r))

-- not used in this puzzle; we just use analyze tail instead
uncons :: Seq a -> Maybe (a, Seq a)
uncons Empty           = Nothing
uncons (Unit x)        = Just (x, Empty)
uncons (Unit x  :++:r) = Just (x, r)
uncons ((p:++:q):++:r) = uncons (p:++:(q:++:r))

-----------------------------------------------------------------------
-- potential function

pot :: Seq a -> Int
pot = error "this is the puzzle"

-- constants used in properties below, set these to whatever you need
-- (but not too large!)
k1, k2 :: Int
k1 = 2
k2 = 3

-----------------------------------------------------------------------
-- QuickCheck properties

prop_Potential :: Seq Int -> Property
prop_Potential p =
  0 <=? pot p

prop_Amortized_Append :: Seq Int -> Seq Int -> Property
prop_Amortized_Append p q =
  1 + pot (p +++ q) <=? k1 + pot p + pot q

prop_Amortized_Tail :: Seq Int -> Property
prop_Amortized_Tail p =
  p /= Empty ==>
    1 + rots p + pot (tail p) <=? k2 + pot p
 where
  -- number of rotations tail would have performed on this input
  rots ((p:++:q):++:r) = 1 + rots (p:++:(q:++:r))
  rots _               = 0

infix 4 <=?
(<=?) :: (Ord a, Show a) => a -> a -> Property
x <=? y = whenFail (putStrLn (show x ++ " /<= " ++ show y)) $ x <= y

-- main
main :: IO ()
main =
  do putStrLn "--- prop_Potential"
     quickCheckWith args prop_Potential
     putStrLn "--- prop_Amortized_Append"
     quickCheckWith args prop_Amortized_Append
     putStrLn "--- prop_Amortized_Tail"
     quickCheckWith args prop_Amortized_Tail
 where
  args = stdArgs{ maxSuccess = 1000 }

-----------------------------------------------------------------------
-- Arbitrary instance

instance Arbitrary a => Arbitrary (Seq a) where
  arbitrary =
    frequency
    [ (1,  return Empty)
    , (50, sized arb)
    ]
   where
    arb n = frequency
            [ (1, Unit `fmap` arbitrary)
            , (n, do p <- arb (n2 + 1) -- make it left-leaning (good for bugs)
                     q <- arb n2
                     return (p :++: q))
            ]
     where
      n2 = n `div` 2

  shrink (p :++: q) = [ p, q ]
                   ++ [ p' :++: q | p' <- shrink p ]
                   ++ [ p :++: q' | q' <- shrink q ]
  shrink (Unit x)   = [ Unit x' | x' <- shrink x ]
  shrink Empty      = []
