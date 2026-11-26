module Main
sig inc :: Int -> Int
def inc x = (+ x _)
sig badAdd :: Int -> Int
def badAdd x y = (+ x y)
sig badParse :: Int -> Int
def badParse x = (+ x
sig needsSig :: Int -> Int
def needsSig x = (* x 2)
def orphanDef x = x
sig kHole :: a -> Int
def kHole x = ?h
