-- Random Exercise
-- Factioral
factorial :: (Integral a) => a -> a
factorial 0 = 1
factorial n = n * factorial (n - 1)

-- 99-Haskel Exercises

-- 1.Last
last' :: [b] -> b
last' [] = error "Non esiste un ultimo elemento di una lista vuota"
last' [t] = t
last' (x : xs) = last' xs

-- 2. Penultimate
myButLast :: [a] -> a
myButLast [] = error "Non esiste un penultimo elemento di una lista vuota"
myButLast [x, y] = x
myButLast (x : xs) = myButLast xs

-- 3. Find a element in a given index in a list
elementAt :: [a] -> Int -> Maybe a
elementAt [] _ = Nothing
elementAt a n
  | n < 1 = Nothing
elementAt (x : _) 1 = Just x
elementAt (x : xs) i = elementAt xs (i - 1)

-- 4. Find the number of elements on a list
myLength :: [a] -> Int
myLength [] = 0
myLength (x : xs) = 1 + myLength xs

-- 5. Reverse a list of element
myReverse :: [a] -> [a]
myReverse list = helper list []
  where
    helper :: [a] -> [a] -> [a]
    helper [] reversedList = reversedList
    helper (x : xs) reversedList = helper xs (x : reversedList)

-- 6. Palindrome function
{-
In this exercise we have to use the inverted list because a recursive approch exist but it will cost O(n^2) because
we have to iterate every call to the last value for n element resulting an n*n
-}

isPalindrome :: (Eq a) => [a] -> Bool
isPalindrome list = list == helper list []
  where
    helper :: [a] -> [a] -> [a]
    helper [] reversedList = reversedList
    helper (x : xs) reversedList = helper xs (x : reversedList)

-- 7. Flatten -> Take a list of lists and ouput a single list of elements Ex. [1,2,[3,4,[5]]] -> [1,2,3,4,5]

-- Personalized data type for the Nested List because Haskell can use a two level list but can't use multilevel list
data NestedList a
  = Elem a
  | List [NestedList a]
  deriving (Show) -- deriving is used to inherit the genreals function like print or compare

flatten :: NestedList a -> [a]
flatten (List []) = []
flatten (Elem x) = [x]
flatten (List (x : xs)) = flatten x ++ flatten (List xs)
-- The problem was that I created a custom data type and I needed in the call to define the type of the input value

-- 8. Eliminates consecutive elements in a list of values
-- Eq is the class of types that can be compared using like == or /=
compress :: Eq a => [a] -> [a]
compress [] = []
compress [a] = [a]
compress (x : y : ys)
    | x /= y = x : compress (y : ys)
    | x == y = compress (y : ys)

-- 9. Pack consecutive duplicates of a list of elements into sublists.
pack :: Eq a => [a] -> [[a]]
pack [] = []
pack [a] = [[a]]
pack (x : y : ys)
    |   x == y    = (x : equalList) : otherLists
    |   otherwise = [x] : pack (y : ys)
    where
        (equalList : otherLists) = pack (y : ys)

-- 10. Use the pack function wrote on the other exercise to encode the data on a tuple formed (n, e) number of the duplicates n of the element e
encode :: Eq a => [a] -> [(Int, a)]
encode [] = []
encode [a] = [(1, a)]
encode x =
    let packResult = pack x
    in map (\counting -> (length counting, head counting)) packResult
-- Problem was that I doesn´t know how to map the expected outpat pattern with the output of the function pack so I had to use map that take a function
-- that in my case is counting the \ is only to tell haskell to do it for all the lists on the list use lenght to count and head to pick the first element
-- and in the end the list to where perform the counting

-- 11. Modify the encode function in such way that if an element has no duplicates is copied into the result list. Only elements with duplicates are trasferred
-- as (Multiple n x)

-- Data type Encoding
data Encoding a
    = Single a
    | Multiple Int a
    deriving (Show)

encodeMultiplexer :: Eq a => [a] -> [Encoding a]
encodeMultiplexer [] = []
encodeMultiplexer x =
    let encodeResult = encode x
    in map (\(count, char) ->
        if count == 1
            then Single  char
            else Multiple count  char
        ) encodeResult


