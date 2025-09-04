doubleEven :: [Int] -> [Int]
doubleEven xs = [if even x then 2 * x else x | x <- xs]
sumOdd :: [Int] -> Int
sumOdd xs = sum [x | x <- xs, odd x]

absList :: [Int] -> [Int]
absList xs = [abs x | x <- xs]

myLength :: [a] -> Int
myLength [] = 0
myLength (_:xs) = 1 + myLength xs

myReverse :: [a] -> [a]
myReverse [] = []
myReverse (x:xs) = myReverse xs ++ [x]

myMaximum :: Ord a => [a] -> a
myMaximum [x] = x
myMaximum (x:xs) = max x (myMaximum xs)

pythagoreanTriples :: [(Int, Int, Int)]
pythagoreanTriples =
  [(a,b,c) | a <- [1..20], b <- [1..20], c <- [1..20], a^2 + b^2 == c^2]

fib :: Int -> Int
fib 0 = 0
fib 1 = 1
fib n = fib (n-1) + fib (n-2)


main :: IO ()
main = do
    print ("doubleEven:",doubleEven [1,2,3,4,5])       -- [1,4,3,8,5]
    print ("sumOdd",sumOdd [1,2,3,4,5])           -- 9
    print ("absList",absList [-3, 5, -7])          -- [3,5,7]
    print ("myLength",myLength [1,2,3,4])           -- 4
    print ("myReverse",myReverse [1,2,3])            -- [3,2,1]
    print ("myMaximum", myMaximum [3,7,2,9,4])        -- 9
    print (take 10 pythagoreanTriples)   -- перші 10 трійок
    print (map fib [0..10])              -- [0,1,1,2,3,5,8,13,21,34,55]
