module Control.TupleApplication(
    applyLeft
) where

applyLeft :: (a -> a') -> (a, b) -> (a', b)
applyLeft f (x , y) = (f x, y)