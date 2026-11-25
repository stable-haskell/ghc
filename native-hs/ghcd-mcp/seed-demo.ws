module Main
sig inc :: Int -> Int
def inc x = (+ x 1)
sig double :: Int -> Int
def double x = (* x 2)
sig quad :: Int -> Int
def quad x = (double (double x))
sig useHole :: Int -> Int
def useHole x = (+ x _)
sig poly :: a -> a
def poly x = x
