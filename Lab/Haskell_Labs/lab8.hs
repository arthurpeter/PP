import Data.Bits

-- 8.1.1
fact :: Int -> Int
fact n = factHelper n 1
  where
    factHelper :: Int -> Int -> Int
    factHelper 0 acc = acc
    factHelper n acc = factHelper (n - 1) (acc * n)

-- 8.1.2
mygcd :: Int -> Int -> Int
mygcd a b = gcdHelper (abs a) (abs b)
  where
   gcdHelper :: Int -> Int -> Int
   gcdHelper x 0 = x
   gcdHelper x y = gcdHelper y (x `mod` y)

-- 8.1.3
mySqrt :: Int -> Int
mySqrt a = round (sqrtIter (fromIntegral a))
  where
    sqrtIter :: Double -> Double
    sqrtIter x
      | abs (x * x - fromIntegral a) < 1e-6 = x
      | otherwise = sqrtIter ((x + fromIntegral a / x) / 2)

-- 8.1.4
mymin :: [Int] -> Int
mymin [] = error "Empty list"
mymin [x] = x
mymin (x:xs)
  | x < minTail = x
  | otherwise = minTail
  where
    minTail = mymin xs

mymax :: [Int] -> Int
mymax [] = error "Empty list"
mymax [x] = x
mymax (x:xs)
  | x > maxTail = x
  | otherwise = maxTail
  where
    maxTail = mymax xs

-- 8.1.5
unique :: [Int] -> [Int]
unique [] = []
unique (x:xs)
  | x `elem` xs = unique xs
  | otherwise = x : unique xs

-- 8.1.6 , 8.1.7
fizzBuzz :: [Int] -> [String]
fizzBuzz = map fizzBuzzSingle
  where
    fizzBuzzSingle :: Int -> String
    fizzBuzzSingle n
      | mod n 105 == 0 = "FizzBuzzBazz"
      | n `mod` 21 == 0 = "FizzBazz"
      | n `mod` 35 == 0 = "BuzzBazz"
      | n `mod` 7 == 0 = "Bazz"
      | n `mod` 15 == 0 = "FizzBuzz"
      | n `mod` 3 == 0 = "Fizz"
      | n `mod` 5 == 0 = "Buzz"
      | otherwise = show n

-- 8.2.1
s1 1 = True
s1 2 = True
s1 _ = False

s2 x = mod x 2 == 0

s3 _ = False

mem :: (Integer -> Bool) -> Integer -> Bool
mem set x = set x

-- 8.2.2
s4 n = n > 0 && (n .&. (n - 1)) == 0

-- 8.2.3
s5 :: Integer -> Bool
s5 n = n >= 0

-- 8.2.4
intersection :: (Integer -> Bool) -> (Integer -> Bool) -> (Integer -> Bool)
intersection set1 set2 = \x -> set1 x && set2 x

-- 8.2.5
intersection' :: (Integer -> Bool) -> (Integer -> Bool) -> Integer -> Bool
intersection' set1 set2 x = set1 x && set2 x


-- 8.2.6
toSet :: [Integer] -> (Integer -> Bool)
toSet xs = \x -> elem x xs

-- 8.2.7
capList :: [Integer -> Bool] -> Integer -> Bool
capList [] _ = True
capList sets x = foldr (\set acc -> set x && acc) True sets

-- 8.2.8
capList' :: [Integer -> Bool] -> Integer -> Bool
capList' [] _ = True
capList' (f:fs) x = f x && capList' fs x

-- 8.2.9
setsOperation :: [Integer -> Bool] -> ((Integer -> Bool) -> (Integer -> Bool) -> (Integer -> Bool)) -> (Integer -> Bool)
setsOperation [] _ = const False
setsOperation (f:fs) op = foldr op f fs

-- 8.2.10
applySet :: (Integer -> Bool) -> [Integer] -> [Integer]
applySet _ [] = []
applySet set (x:xs)
    | set x     = x : applySet set xs
    | otherwise = applySet set xs

-- 8.2.11
partitionSet :: (Integer -> Bool) -> [Integer] -> ([Integer], [Integer])
partitionSet _ [] = ([], [])
partitionSet set (x:xs)
    | set x     = (x : inSet, notInSet)
    | otherwise = (inSet, x : notInSet)
  where
    (inSet, notInSet) = partitionSet set xs
