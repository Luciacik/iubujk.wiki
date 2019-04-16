prime :: Int -> Bool
prime 1 = False
prime 2 = True           
prime n | n < 0 = error "Zaporne cislo"
           |(length [x | x <- [2 .. n-1], mod n x == 0]) > 0 = False
		   | otherwise = True

discernPrimes :: [Int] -> [(Int,Bool)]
discernPrimes [] = []
discernPrimes (x:xs) =  (x,prime x):discernPrimes(xs)

longiness :: [[a]] -> [Bool]
longiness = map(\xs -> length xs > 7) 

--parneStringy :: String -> Bool
--parneStringy  = map $ foldr (const not) True

--vyhodPrazdne :: [[String]] -> [[String]]
--vyhodPrazdne xss = filter ( parneStringy xss True )

obsahujuceParne :: String ->[[String]] -> [[String]]
 filter zoznamParnych xxs 
 where
 zoznamParnych xs = any (odd . length) xs

radost :: String -> String
radost x = helper [] x
    where 
        helper acc [] = acc ++ "Mhm, ou Yeah!"
        helper acc (c:str) = helper (acc ++ (chr ((ord c)+1)):c:[]) str



  -- dvojprvkový zoznam píšeme radšej takto:
  [x,y]
  -- ako takto
  x:y:[]
  -- nie je to na dolámanie rúk síce, ale porovnajte nasledovné dva zápisy:
  ((chr ((ord c)+1)):c:[])
  [chr ((ord c)+1), c]
 