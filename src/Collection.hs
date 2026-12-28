module Collection (Collection, frontiers, closure) where

import qualified Data.Set as Set

{- | Collections that can be merged and subtracted.

Instances should satisfy the following

[Emptiness] @'nil' a = (a == 'mempty')@
[Restoration] @(a \\\\ b) '<>' b = a '<>' b@
[Exhaustion] @'nil' (a \\\\ (a '<>' b))@
-}
class (Monoid c) => Collection c where
    nil :: c -> Bool
    (\\) :: c -> c -> c

instance (Ord a) => Collection (Set.Set a) where
    nil = Set.null
    (\\) = (Set.\\)

---

-- | The list of all elements added to a collection under repeated application of an endomorphism, until stabilized
frontiers :: (Collection c) => (c -> c) -> c -> [c]
frontiers step start =
    takeWhile (not . nil) . map snd $
        iterate advance (start, start)
  where
    advance (seen, frontier) =
        let new = step frontier \\ seen
         in (seen <> new, new)

closure :: (Collection c) => (c -> c) -> c -> c
closure step start = foldr (<>) start (frontiers step start)
