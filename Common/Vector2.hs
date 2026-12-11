module AdventOfCode.Common.Vector2 where

type Vec2 a = (a, a)

add :: Num a => Vec2 a -> Vec2 a -> Vec2 a
add (x1,y1) (x2,y2) = (x1+x2, y1+y2)

sub :: Num a => Vec2 a -> Vec2 a -> Vec2 a
sub (x1,y1) (x2,y2) = (x1-x2, y1-y2)

rot90 :: Num a => Vec2 a -> Vec2 a
rot90 (x,y) = (negate y, x)
