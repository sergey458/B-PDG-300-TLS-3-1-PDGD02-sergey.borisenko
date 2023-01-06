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
    | (max c '0' == '0') && (min c '0' == '0') = True
    | (max c '1' == '1') && (min c '1' == '1') = True
    | (max c '2' == '2') && (min c '2' == '2') = True
    | (max c '3' == '3') && (min c '3' == '3') = True
    | (max c '4' == '4') && (min c '4' == '4') = True
    | (max c '5' == '5') && (min c '5' == '5') = True
    | (max c '6' == '6') && (min c '6' == '6') = True
    | (max c '7' == '7') && (min c '7' == '7') = True
    | (max c '8' == '8') && (min c '8' == '8') = True
    | (max c '9' == '9') && (min c '9' == '9') = True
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

-- 9) Affiche la String (paramètre) et sa taille
printAndGetLength :: String -> IO Int
printAndGetLength x = putStrLn x >> return (length x)

-- lar : largeur, lon : longueur, air : tous les caractères (tours)
doBoxString :: Int -> Int -> Int -> String
doBoxString lar lon 0 = "+"
doBoxString lar lon air
    | air == lar * lon = "+"++(doBoxString lar lon (air - 1))
    | air == lon - 1 = "+"++(doBoxString lar lon (air - 1))
    | air + lon - 1 == lar * lon = "+\n"++(doBoxString lar lon (air - 1))
    | air < lon = "-"++(doBoxString lar lon (air - 1))
    | air > lar * lon - lon = "-"++(doBoxString lar lon (air - 1))
    | (air - 1) `mod` lon == 0 = "|\n"++(doBoxString lar lon (air - 1))
    | air `mod` lon == 0 && air /= lon = "|"++(doBoxString lar lon (air - 1))
    | air == lon = (doBoxString lar lon (air - 1))
    | otherwise = " "++(doBoxString lar lon (air - 1))

-- 10) 
printBox :: Int -> IO ()
printBox x
    | max x 0 == 0 = return ()
    | max x 1 == 1 = putStrLn "++" >> return ()
    | max x 2 == 2 = putStrLn "+--+\n+--+" >> return ()
    | otherwise = putStrLn (doBoxString x (x * 2) (x * 2 * x)) >> return ()

myCompare :: Char -> Char -> Char
myCompare a b = max a b