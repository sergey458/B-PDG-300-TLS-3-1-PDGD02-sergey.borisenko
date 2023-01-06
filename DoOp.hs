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
    | (air `mod` lon == 0) && (air /= lon) = "|"++(doBoxString lar lon (air - 1))
    | air == lon = (doBoxString lar lon (air - 1))
    | otherwise = " "++(doBoxString lar lon (air - 1))

-- 10) 
printBox :: Int -> IO ()
printBox x
    | x <= 0 = return ()
    | x == 1 = putStrLn "++" >> return ()
    | x == 2 = putStrLn "+--+\n+--+" >> return ()
    | otherwise = putStrLn (doBoxString x (x * 2) (x * 2 * x)) >>  return ()