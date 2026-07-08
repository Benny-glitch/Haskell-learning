-- Factioral
factorial :: (Integral a) => a -> a
factorial 0 = 1
factorial n = n * factorial (n - 1)

-- Last
last' :: [b] -> b
last' [] = error "Non esiste un ultimo elemento di una lista vuota"
last' [t] = t
last' (x : xs) = last' xs
