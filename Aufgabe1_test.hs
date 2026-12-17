{-# LANGUAGE TemplateHaskell #-}

import Aufgabe1

import Data.List (genericLength)
import Test.QuickCheck hiding (shrink)
import Test.QuickCheck.All

-- stretching must keep the rest of the string
prop_stretch_example = stretch 'a' 3 "abc" == "aaabc"

-- every other char survives, every c becomes n c's
prop_stretch_length c (NonNegative n) s =
  genericLength (stretch c n s) == genericLength (filter (/= c) s) + n * genericLength (filter (== c) s)

prop_stretch_others c (NonNegative n) s = filter (/= c) (stretch c n s) == filter (/= c) s

-- shrinking a stretched string with no runs of c gives back the original
prop_shrink_stretch c (Positive n) s =
  noRuns s ==> shrink c (stretch c n s) == s
  where noRuns xs = and [not (x == c && y == c) | (x, y) <- zip xs (drop 1 xs)]

-- needed so newer GHCs let quickCheckAll see the props above
return []

-- quickCheckAll generates test cases for all 'prop_*' properties
main = $(quickCheckAll)
