{-  
-- EPITECH PROJECT, 2023
-- Haskell Pool Day 2
-- File description:
-- Haskell Pool Day 2
-}  

main :: IO ()
main = putStrLn $ "hello"

-- 1)
myElem :: Eq a => a -> [a] -> Bool
myElem _ [] = False
myElem elem (a:ax)
    | elem /= a = myElem elem ax
    | elem == a = True

-- 2)
safeDiv :: Int -> Int -> Maybe Int
safeDiv _ 0 = Nothing
safeDiv x y = Just (div x y)

-- 3)
safeNth :: [a] -> Int -> Maybe a
safeNth [] _ = Nothing
safeNth (x:_) 0 = Just x
safeNth (_:x) n
    | n < 0 = Nothing
    | otherwise = safeNth x (n - 1)

-- 4)
safeSucc :: Maybe Int -> Maybe Int
safeSucc Nothing = Nothing
safeSucc (Just x) = (Just (x + 1))

-- 5)
myLookup :: Eq a => a -> [(a, b)] -> Maybe b
myLookup _ [] = Nothing
myLookup key (x:xs)
    | fst x == key = Just (snd x)
    | otherwise = myLookup key xs

-- 6)
maybeDo :: (a -> b -> c) -> Maybe a -> Maybe b -> Maybe c
maybeDo z Nothing y = Nothing
maybeDo z x Nothing = Nothing
maybeDo z (Just x) (Just y) = Just (z x y)
