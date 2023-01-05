{-  
-- EPITECH PROJECT, 2023
-- Haskell Pool Day 2
-- File description:
-- Haskell Pool Day 2
-}  

main :: IO ()
main = putStrLn $ "hello"

myElem :: Eq a => a -> [a] -> Bool
myElem _ [] = False
myElem elem (a:ax)
    | elem /= a = myElem elem ax
    | elem == a = True