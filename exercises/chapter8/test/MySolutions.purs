module Test.MySolutions where

import Prelude

import Data.Array (head, tail, foldM)
import Data.Maybe (Maybe)

-- Note to reader: Add your solutions to this file

{-

(Easy) Write a function third that returns the third element of an array with three or more elements. 
Your function should return an appropriate Maybe type. Hint: Look up the types of the head and tail
 functions from the Data.Array module in the arrays package. Use do notation with the Maybe monad to
  combine these functions.
-}



third :: forall a. Array a -> Maybe a
third arr = do
    _ <- head arr
    third <- tail arr >>= tail >>= head
    pure third

{-
write a function possibleSums which uses foldM to determine all possible totals that could be made 
using a set of coins. The coins will be specified as an array which contains the value of each coin.
Your function should have the following result:
> possibleSums []
[0]

> possibleSums [1, 2, 10]
[0, 1, 2, 3, 10, 11, 12, 13]

Hint: this function can be written as a one-liner using foldM. You might want to use the nub and sort 
functions to remove duplicates and sort the result
-}

possibleSums :: Array Int -> Array Int
possibleSums arr = do