module Data.Vector2(
    Vector2(Vector2, xPos, yPos),
    Coord,

    inBounds,

    divVec, modVec, modVecInt
) where

data Vector2 a = Vector2 {xPos :: a, yPos :: a}
    deriving (Eq)

type Coord = Vector2 Int

-- Check whether a Vector2 is within some bounds, lower inclusive bound and exclusive upper bound
inBounds :: Ord a => Vector2 a -> Vector2 a -> Vector2 a -> Bool
inBounds l h p = x >= lx && y >= ly && x < hx && y < hy
               where Vector2 lx ly = l
                     Vector2 hx hy = h
                     Vector2 x  y  = p

instance Show a => Show (Vector2 a) where
    show (Vector2 x y)= "v(" ++ shows x (", " ++ shows y ")")

instance Functor Vector2 where
    fmap   = (<*>) . pure
    x <$ _ = pure x

instance Applicative Vector2 where
    pure x  = Vector2 x x
    
    fv <*> v = Vector2 (fx x) (fy y)
             where (Vector2 fx fy) = fv
                   (Vector2 x  y ) = v

instance Num a => Num (Vector2 a) where
    -- Binary Num Functions
    (+) = liftA2 (+)
    (-) = liftA2 (-)
    (*) = liftA2 (*)

    -- Single Num Functions
    negate = fmap negate
    abs    = fmap negate
    signum = fmap signum

    -- Special Case Function
    fromInteger = pure . fromInteger

-- Special mod and div functions as a Vector2 cannot be an integral
divVec :: Integral a => Vector2 a -> Vector2 a -> Vector2 a
divVec = liftA2 div

modVec :: Integral a => Vector2 a -> Vector2 a -> Vector2 a
modVec = liftA2 mod

modVecInt :: Integral a => Vector2 a -> Vector2 a -> a
modVecInt (Vector2 _ y1) (Vector2 0 y2) = mod y1 y2
modVecInt (Vector2 x1 _) (Vector2 x2 0) = mod x1 x2
modVecInt v1            v2            = min (xPos vecMod) (yPos vecMod)
                                      where vecMod = modVec v1 v2