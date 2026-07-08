-- Random Exercise
-- Factioral
factorial :: (Integral a) => a -> a
factorial x =
  if x < 0
    then error "Non esiste il fattoriale di un numero negativo"
    else x
factorial 0 = 1
factorial n = n * factorial (n - 1)

-- 99-Haskel Exercises

-- 1.Last
last' :: [b] -> b
last' [] = error "Non esiste un ultimo elemento di una lista vuota"
last' [t] = t
last' (x : xs) = last' xs
