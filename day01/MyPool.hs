myNext :: Int -> Int
myNext n = n + 1

myAreYouNeg :: Int -> Bool
myAreYouNeg n = n < 0

myMakeMeAbs :: Int -> Int
myMakeMeAbs n = if n < 0 then (-n) else n

myWhoAreTheLittle :: Int -> Int -> Int
myWhoAreTheLittle a b = if a <= b then a else b

myWhoAreTheBest :: Int -> Int -> Int
myWhoAreTheBest a b = if a >= b then a else b

myGroupMe :: a -> b -> (a, b)
myGroupMe x y = (x, y)

myGroupMeMore :: a -> b -> c -> (a, b, c)
myGroupMeMore x y z = (x, y, z)

myPrems :: (a, b) -> a
myPrems (x, _) = x

myScd :: (a, b) -> b
myScd (_, y) = y

myChangeMe :: (a, b) -> (b, a)
myChangeMe (x, y) = (y, x)

myBigBrain :: [a] -> a
myBigBrain []    = error "myBigBrain: empty list"
myBigBrain (x:_) = x

myCutHead :: [a] -> [a]
myCutHead []     = error "myCutHead: empty list"
myCutHead (_:xs) = xs

myCountMe :: [a] -> Int
myCountMe []     = 0
myCountMe (_:xs) = 1 + myCountMe xs

myAtIndex :: [a] -> Int -> a
myAtIndex [] _          = error "myAtIndex: index out of bounds"
myAtIndex _ n | n < 0   = error "myAtIndex: negative index"
myAtIndex (x:_) 0       = x
myAtIndex (_:xs) n      = myAtIndex xs (n - 1)

mySlice :: Int -> [a] -> [a]
mySlice _ []         = []
mySlice n _   | n <= 0 = []
mySlice n (x:xs)     = x : mySlice (n - 1) xs

myLetMeGo :: Int -> [a] -> [a]
myLetMeGo _ []       = []
myLetMeGo n xs | n <= 0 = xs
myLetMeGo n (_:xs)   = myLetMeGo (n - 1) xs

myAddMe :: [a] -> [a] -> [a]
myAddMe [] ys     = ys
myAddMe (x:xs) ys = x : myAddMe xs ys

myUpsideDown :: [a] -> [a]
myUpsideDown [] = []
myUpsideDown (x:xs) = myUpsideDown xs `append` [x]
  where
    append [] ys = ys
    append (a:as) ys = a : append as ys

myWithoutMe :: [a] -> [a]
myWithoutMe [] = error "myWithoutMe : empty list"
myWithoutMe xs = myInit xs
  where
    myInit [] = error "myWithoutMe : empty list"
    myInit [_] = []
    myInit (x:xs) = x : myInit xs

myEnd :: [a] -> a
myEnd [] = error "myEnd : empty list"
myEnd [x] = x
myEnd (_:xs) = myEnd xs

myListZipper :: [a] -> [b] -> [(a, b)]
myListZipper [] _ = []
myListZipper _ [] = []
myListZipper (x:xs) (y:ys) = (x, y) : myListZipper xs ys

myApplyEvery :: (a -> b) -> [a] -> [b]
myApplyEvery _ [] = []
myApplyEvery f (x:xs) = f x : myApplyEvery f xs

myJustTheTruth :: (a -> Bool) -> [a] -> [a]
myJustTheTruth _ [] = []
myJustTheTruth p (x:xs)
  | p x       = x : myJustTheTruth p xs
  | otherwise = myJustTheTruth p xs

myBeautifulSort :: (a -> a -> Bool) -> [a] -> [a]
myBeautifulSort _ [] = []
myBeautifulSort _ [x] = [x]
myBeautifulSort p (x:xs) =
  let smaller = myBeautifulSort p [y | y <- xs, not (p y x)]
      bigger = myBeautifulSort p [y | y <- xs, p y x]
  in smaller ++ [x] ++ bigger  