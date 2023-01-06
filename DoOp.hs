{-  
-- EPITECH PROJECT, 2023
-- Haskell Pool Day 2
-- File description:
-- Haskell Pool Day 2
-}  

main :: IO ()
main = putStrLn $ "hello"

-- 1) Détecte un élément dans une liste
myElem :: Eq a => a -> [a] -> Bool
myElem _ [] = False
myElem elem (a:ax)
    | elem /= a = myElem elem ax
    | elem == a = True

-- 2) Division sûre, cas de x/0
safeDiv :: Int -> Int -> Maybe Int
safeDiv _ 0 = Nothing
safeDiv x y = Just (div x y)

-- 3) Renvoie la valeur d'une liste en fonction de l'indice sinon Nothing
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

-- 5) Renvoie une valeur d'un dictionnaire en fonction de la clé
myLookup :: Eq a => a -> [(a, b)] -> Maybe b
myLookup _ [] = Nothing
myLookup key (x:xs)
    | fst x == key = Just (snd x)
    | otherwise = myLookup key xs

-- 6) Applique une opération aux 2 paramètres
maybeDo :: (a -> b -> c) -> Maybe a -> Maybe b -> Maybe c
maybeDo z Nothing y = Nothing
maybeDo z x Nothing = Nothing
maybeDo z (Just x) (Just y) = Just (z x y)

-- Détecte des CHIFFRES
isDigit :: Char -> Bool
isDigit c
    | c == '0' = True
    | c == '1' = True
    | c == '2' = True
    | c == '3' = True
    | c == '4' = True
    | c == '5' = True
    | c == '6' = True
    | c == '7' = True
    | c == '8' = True
    | c == '9' = True
    | otherwise = False

-- Détecte des nombres, problème quand pas de paramètres
isNumber :: [Char] -> Bool
isNumber [] = True
isNumber (x:xs)
    | isDigit x == True = isNumber xs
    | isDigit x == False = False

-- 7) Renvoie la chaîne de caractères si c'est un nombre
readInt :: [Char] -> Maybe Int
readInt [] = Nothing
readInt (x:xs)
    | x == '-' && isNumber xs == False = Nothing
    | x /= '-' && isNumber (x:xs) == False = Nothing
    | otherwise = (Just (read (x:xs)::Int))

-- 8) Renvoie la longeur de la ligne entrée
getLineLength :: IO Int
getLineLength = getLine >>= (\str -> return (length str))

-- 9)
printAndGetLength :: String -> IO Int
printAndGetLength x = putStrLn x >> return (length x)
--printAndGetLength = getLine >>= (\str -> return (length str))