---------------------------------------------------------
-- HC7T1 & HC7T2: Color Type with Eq & Ord Instances
---------------------------------------------------------

data Color = Red | Green | Blue
    deriving (Show, Read, Enum, Bounded)

instance Eq Color where
    Red   == Red   = True
    Green == Green = True
    Blue  == Blue  = True
    _     == _     = False

instance Ord Color where
    Red   <= _     = True
    Green <= Green = True
    Green <= Blue  = True
    Blue  <= Blue  = True
    _     <= _     = False

---------------------------------------------------------
-- HC7T3: compareValues (Eq + Ord constraints)
---------------------------------------------------------

compareValues :: (Eq a, Ord a) => a -> a -> a
compareValues a b
    | a >= b    = a
    | otherwise = b

---------------------------------------------------------
-- HC7T4: Shape Type with Show & Read Instances
---------------------------------------------------------

data Shape = Circle Double | Rectangle Double Double

instance Show Shape where
    show (Circle r) = "Circle " ++ show r
    show (Rectangle w h) = "Rectangle " ++ show w ++ " " ++ show h

instance Read Shape where
    readsPrec _ input =
        case words input of
            ("Circle":r:_) ->
                [(Circle (read r), "")]
            ("Rectangle":w:h:_) ->
                [(Rectangle (read w) (read h), "")]
            _ -> []

---------------------------------------------------------
-- HC7T5: squareArea (Num constraint)
---------------------------------------------------------

squareArea :: Num a => a -> a
squareArea side = side * side

---------------------------------------------------------
-- HC7T6: circleCircumference (Integral + Floating)
---------------------------------------------------------

circleCircumference :: (Real a, Floating b) => a -> b
circleCircumference r = 2 * pi * realToFrac r

---------------------------------------------------------
-- HC7T7: nextColor using Enum + Bounded
---------------------------------------------------------

nextColor :: Color -> Color
nextColor col
    | col == maxBound = minBound
    | otherwise       = succ col

---------------------------------------------------------
-- HC7T8: parseShape (safe Read)
---------------------------------------------------------

parseShape :: String -> Maybe Shape
parseShape str =
    case reads str of
        [(shape, "")] -> Just shape
        _             -> Nothing

---------------------------------------------------------
-- HC7T9: Describable type class
---------------------------------------------------------

class Describable a where
    describe :: a -> String

instance Describable Bool where
    describe True  = "This is True."
    describe False = "This is False."

instance Describable Shape where
    describe (Circle r) = "A circle with radius " ++ show r
    describe (Rectangle w h) =
        "A rectangle " ++ show w ++ " wide and " ++ show h ++ " tall."

---------------------------------------------------------
-- HC7T10: describeAndCompare
---------------------------------------------------------

describeAndCompare :: (Describable a, Ord a) => a -> a -> String
describeAndCompare a b =
    if a >= b then describe a else describe b

---------------------------------------------------------
-- MAIN FUNCTION (Demonstrates all tasks)
---------------------------------------------------------

main :: IO ()
main = do
    putStrLn "HC7T1 & HC7T2: Color Eq and Ord"
    print (Red == Red)
    print (Green > Red)
    print (compareValues Red Blue)

    putStrLn "\nHC7T4: Shape Show & Read"
    let c = Circle 5
    let r = Rectangle 3 4
    print c
    print r

    putStrLn "\nHC7T5: Area of Square"
    print (squareArea 6)

    putStrLn "\nHC7T6: Circle Circumference"
    print (circleCircumference 7 :: Double)

    putStrLn "\nHC7T7: Next Color"
    print (nextColor Red)
    print (nextColor Blue)

    putStrLn "\nHC7T8: Parse Shape"
    print (parseShape "Circle 10")
    print (parseShape "Rectangle 4 8")
    print (parseShape "InvalidShape")

    putStrLn "\nHC7T9: Describable Instances"
    putStrLn (describe True)
    putStrLn (describe (Circle 3))

    putStrLn "\nHC7T10: describeAndCompare"
    putStrLn (describeAndCompare (Rectangle 3 4) (Rectangle 2 2))
