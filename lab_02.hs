mySign :: Int -> String
mySign num
    | num < 0 = "Negativ"
    | num == 0 = "Nulla"
    | otherwise = "Pozitiv"

myMax num1 num2
    | num1 > num2 = num1
    | otherwise = num2

myEQ2Solve :: Double -> Double -> Double -> (Double, Double)
myEQ2Solve a b c
    | delta < 0 = error "Komplex gyokok"
    | delta >= 0 = (x1, x2)
        where 
            delta = b*b-4*a*c
            x1 = (-b + sqrt delta)/(2*a)
            x2 = (-b - sqrt delta)/(2*a)

myEQ2Solve_ :: Double -> Double -> Double -> String
myEQ2Solve_ a b c 
    | delta < 0 = "Komplex gyokok"
    | delta >= 0 = show (x1, x2)
        where 
            delta = b*b-4*a*c
            x1 = (-b + sqrt delta)/(2*a)
            x2 = (-b - sqrt delta)/(2*a)


testEq :: Ord a => (a, a) -> (a, a) -> Bool
testEq t1 t2 
    | x1 == y2 && x2 == y1 || x1 == y1 && x2 == y2 = True
    | otherwise = False
        where
            (x1, x2) = t1
            (y1, y2) = t2

