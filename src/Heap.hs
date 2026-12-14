module Heap (htake, heapify, hmin, insert, rmMin, Heap (Empty)) where

htake :: (Ord a) => Int -> Heap a -> [a]
htake n h
    | n <= 0 = []
    | otherwise = case minView h of
        Nothing -> []
        Just (a, h') -> a : htake (n - 1) h'

heapify :: (Foldable t, Ord a) => t a -> Heap a
heapify = foldr insert Empty

-- https://en.wikipedia.org/wiki/Pairing_heap

data Heap a = Empty | Heap a [Heap a]
    deriving (Show)

hmin :: Heap a -> Maybe a
hmin (Heap a _) = Just a
hmin Empty = Nothing

instance (Ord a) => Semigroup (Heap a) where
    Empty <> h = h
    h <> Empty = h
    h@(Heap a hs) <> k@(Heap b ks)
        | a <= b = Heap a (k : hs)
        | otherwise = Heap b (h : ks)

instance (Ord a) => Monoid (Heap a) where
    mempty = Empty

insert :: (Ord a) => a -> Heap a -> Heap a
insert a h = (Heap a []) <> h

minView :: (Ord a) => Heap a -> Maybe (a, Heap a)
minView Empty = Nothing
minView (Heap a hs) = Just (a, mergePairs hs)

rmMin :: (Ord a) => Heap a -> Heap a
rmMin h = case minView h of
    Nothing -> Empty
    Just (_, hs) -> hs

mergePairs :: (Ord a) => [Heap a] -> Heap a
mergePairs (h1 : h2 : hs) = (h1 <> h2) <> mergePairs hs
mergePairs [h] = h
mergePairs [] = Empty
