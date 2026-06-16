-- Uebungsblatt 8
-- Aufgabe 1
--a

data ComplexNumber = C 
                    { xPos :: Double,
                      yPos :: Double
                    }

c1 = C 2.3 2.5
c2 = C 3.3 3.3 

multicomplex :: ComplexNumber -> ComplexNumber -> ComplexNumber 
multicomplex a b = C    ((xPos a * xPos b) - (yPos a * yPos b))
                        ((xPos a * yPos b) + (yPos a * xPos b))

instance Semigroup ComplexNumber where
    (C r1 i1) <> (C r2 i2) = C (r1 * r2 - i1 * i2) (r1 * i2 + i1 * r2)

instance Monoid ComplexNumber where
    mempty :: ComplexNumber
    mempty = C 1.0 0.0

instance Show ComplexNumber where
    show (C a b) = show a ++ " + " ++ show b ++ "i"


--b
data RGB = RGB (Int, Int, Int) deriving Show

instance Semigroup RGB where
    (<>) :: RGB -> RGB -> RGB
    (RGB (r1, g1, b1)) <> (RGB (r2, g2, b2)) = RGB (min (r1 + r2) 255, min (g1 + g2) 255, min (b1 + b2) 255)

w :: RGB
w = RGB (200,200,20)


-- Aufgabe 2
--a
op :: Int -> Int -> Int
op 0 0 = 1
op 1 0 = 0
op 0 1 = 0
op 1 1 = 1

--b


--c
instance Semigroup Int where
    (<>) = op

instance Monoid Int where
    mempty :: Int
    mempty = 1


-- Aufgabe 3
--a 
data Triple a = Triple a a a

instance (Show a) => Show (Triple a) where
    show :: Triple a -> String
    show (Triple x y z) = "(" ++ show x ++ ", " ++ show y ++ "," ++ show z ++ ")"


--b
tfst :: Triple a -> a
tfst (Triple x y z) = x

tsnd :: Triple a -> a
tsnd (Triple x y z) = y

ttrd :: Triple a -> a
ttrd (Triple x y z) = z

--c
x :: (Num a) => Triple a -> Triple a -> Triple a
x (Triple a b c) (Triple d e f) = Triple (b*f - c*e) (c*d - a*f)  (a*e - b*f)


--d
instance Functor Triple where
    fmap :: (a -> b) -> Triple a -> Triple b
    fmap f (Triple a b c) = Triple (f a) (f b) (f c)

scalarMult :: Num a => a -> Triple a -> Triple a
scalarMult s v = fmap (*s) v


--pointfree variant
-- scalarMult = fmap . (*)


