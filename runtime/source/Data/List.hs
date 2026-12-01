module Data.List
  ( (++),
    head,
    last,
    tail,
    init,
    uncons,
    singleton,
    null,
    length,
    map,
    reverse,
    intersperse,
    intercalate,
    transpose,
    subsequences,
    permutations,
    foldl,
    foldl,
    foldl1,
    foldl1,
    foldr,
    foldr1,
    concat,
    concatMap,
    and,
    or,
    any,
    all,
    sum,
    product,
    maximum,
    minimum,
    scanl,
    scanl,
    scanl1,
    scanr,
    scanr1,
    mapAccumL,
    mapAccumR,
    iterate,
    iterate',
    repeat,
    replicate,
    cycle,
    unfoldr,
    take,
    drop,
    splitAt,
    takeWhile,
    dropWhile,
    dropWhileEnd,
    span,
    break,
    stripPrefix,
    group,
    inits,
    tails,
    isPrefixOf,
    isSuffixOf,
    isInfixOf,
    isSubsequenceOf,
    elem,
    notElem,
    lookup,
    find,
    filter,
    partition,
    (!!),
    elemIndex,
    elemIndices,
    findIndex,
    findIndices,
    zip,
    zip3,
    zip4,
    zip5,
    zip6,
    zip7,
    zipWith,
    zipWith3,
    zipWith4,
    zipWith5,
    zipWith6,
    zipWith7,
    unzip,
    unzip3,
    unzip4,
    unzip5,
    unzip6,
    unzip7,
    lines,
    words,
    unlines,
    unwords,
    nub,
    delete,
    (\\),
    union,
    intersect,
    sort,
    sortOn,
    insert,
    nubBy,
    deleteBy,
    deleteFirstsBy,
    unionBy,
    intersectBy,
    groupBy,
    sortBy,
    insertBy,
    maximumBy,
    minimumBy,
    genericLength,
    genericTake,
    genericDrop,
    genericSplitAt,
    genericIndex,
    genericReplicate,
  )
where

import Data.Foldable
  ( find,
    fold,
    foldMap,
    foldl,
    foldl',
    foldr',
    maximumBy,
    minimumBy,
    toList,
  )
import Data.Traversable (mapAccumL, mapAccumR)
import Hazy.Helper (placeholder)

infixr 5 ++

(++) :: [a] -> [a] -> [a]
[] ++ ys = ys
(x : xs) ++ ys = x : (xs ++ ys)

head :: [a] -> a
head (x : _) = x
head [] = error "Prelude.head: empty list"

last :: [a] -> a
last [x] = x
last (_ : xs) = last xs
last [] = error "Prelude.last: empty list"

tail :: [a] -> [a]
tail (_ : xs) = xs
tail [] = error "Prelude.tail: empty list"

init :: [a] -> [a]
init [x] = []
init (x : xs) = x : init xs
init [] = error "Prelude.init: empty list"

uncons :: [a] -> Maybe (a, [a])
uncons = placeholder

singleton :: a -> [a]
singleton = placeholder

map :: (a -> b) -> [a] -> [b]
map f [] = []
map f (x : xs) = f x : map f xs

reverse :: [a] -> [a]
reverse = foldl (flip (:)) []

intersperse :: a -> [a] -> [a]
intersperse = placeholder

intercalate :: [a] -> [[a]] -> [a]
intercalate = placeholder

transpose :: [[a]] -> [[a]]
transpose = placeholder

subsequences :: [a] -> [[a]]
subsequences = placeholder

permutations :: [a] -> [[a]]
permutations = placeholder

scanl :: (a -> b -> a) -> a -> [b] -> [a]
scanl f q xs =
  q
    : ( case xs of
          [] -> []
          x : xs -> scanl f (f q x) xs
      )

scanl' :: (b -> a -> b) -> b -> [a] -> [b]
scanl' = placeholder

scanl1 :: (a -> a -> a) -> [a] -> [a]
scanl1 f (x : xs) = scanl f x xs
scanl1 _ [] = []

scanr :: (a -> b -> b) -> b -> [a] -> [b]
scanr f q0 [] = [q0]
scanr f q0 (x : xs) = f x q : qs
  where
    qs@(q : _) = scanr f q0 xs

scanr1 :: (a -> a -> a) -> [a] -> [a]
scanr1 f [] = []
scanr1 f [x] = [x]
scanr1 f (x : xs) = f x q : qs
  where
    qs@(q : _) = scanr1 f xs

iterate :: (a -> a) -> a -> [a]
iterate f x = x : iterate f (f x)

iterate' :: (a -> a) -> a -> [a]
iterate' = placeholder

repeat :: a -> [a]
repeat x = xs where xs = x : xs

replicate :: Int -> a -> [a]
replicate n x = take n (repeat x)

cycle :: [a] -> [a]
cycle [] = error "Prelude.cycle: empty list"
cycle xs = xs' where xs' = xs ++ xs'

unfoldr :: (b -> Maybe (a, b)) -> b -> [a]
unfoldr = placeholder

take :: Int -> [a] -> [a]
take n _ | n <= 0 = []
take _ [] = []
take n (x : xs) = x : take (n - 1) xs

drop :: Int -> [a] -> [a]
drop n xs | n <= 0 = xs
drop _ [] = []
drop n (_ : xs) = drop (n - 1) xs

splitAt :: Int -> [a] -> ([a], [a])
splitAt n xs = (take n xs, drop n xs)

takeWhile :: (a -> Bool) -> [a] -> [a]
takeWhile p [] = []
takeWhile p (x : xs)
  | p x = x : takeWhile p xs
  | otherwise = []

dropWhile :: (a -> Bool) -> [a] -> [a]
dropWhile p [] = []
dropWhile p xs@(x : xs')
  | p x = dropWhile p xs'
  | otherwise = xs

dropWhileEnd :: (a -> Bool) -> [a] -> [a]
dropWhileEnd = placeholder

span, break :: (a -> Bool) -> [a] -> ([a], [a])
span p [] = ([], [])
span p xs@(x : xs')
  | p x = (x : ys, zs)
  | otherwise = ([], xs)
  where
    (ys, zs) = span p xs'
break p = span (not . p)

stripPrefix :: (Eq a) => [a] -> [a] -> Maybe [a]
stripPrefix = placeholder

group :: (Eq a) => [a] -> [[a]]
group = placeholder

inits :: [a] -> [[a]]
inits = placeholder

tails :: [a] -> [[a]]
tails = placeholder

isPrefixOf :: (Eq a) => [a] -> [a] -> Bool
isPrefixOf = placeholder

isSuffixOf :: (Eq a) => [a] -> [a] -> Bool
isSuffixOf = placeholder

isInfixOf :: (Eq a) => [a] -> [a] -> Bool
isInfixOf = placeholder

isSubsequenceOf :: (Eq a) => [a] -> [a] -> Bool
isSubsequenceOf = placeholder

lookup :: (Eq a) => a -> [(a, b)] -> Maybe b
lookup key [] = Nothing
lookup key ((x, y) : xys)
  | key == x = Just y
  | otherwise = lookup key xys

filter :: (a -> Bool) -> [a] -> [a]
filter p [] = []
filter p (x : xs)
  | p x = x : filter p xs
  | otherwise = filter p xs

partition :: (a -> Bool) -> [a] -> ([a], [a])
partition = placeholder

infixl 9 !!

(!!) :: [a] -> Int -> a
xs !! n | n < 0 = error "Prelude.!!: negative index"
[] !! _ = error "Prelude.!!: index too large"
(x : _) !! 0 = x
(_ : xs) !! n = xs !! (n - 1)

elemIndex :: (Eq a) => a -> [a] -> Maybe Int
elemIndex = placeholder

elemIndices :: (Eq a) => a -> [a] -> [Int]
elemIndices = placeholder

findIndex :: (a -> Bool) -> [a] -> Maybe Int
findIndex = placeholder

findIndices :: (a -> Bool) -> [a] -> [Int]
findIndices = placeholder

zip :: [a] -> [b] -> [(a, b)]
zip = zipWith (,)

zip3 :: [a] -> [b] -> [c] -> [(a, b, c)]
zip3 = zipWith3 (,,)

zip4 :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4 = placeholder

zip5 :: [a] -> [b] -> [c] -> [d] -> [e] -> [(a, b, c, d, e)]
zip5 = placeholder

zip6 :: [a] -> [b] -> [c] -> [d] -> [e] -> [f] -> [(a, b, c, d, e, f)]
zip6 = placeholder

zip7 :: [a] -> [b] -> [c] -> [d] -> [e] -> [f] -> [g] -> [(a, b, c, d, e, f, g)]
zip7 = placeholder

zipWith :: (a -> b -> c) -> [a] -> [b] -> [c]
zipWith z (a : as) (b : bs) =
  z a b : zipWith z as bs
zipWith _ _ _ = []

zipWith3 :: (a -> b -> c -> d) -> [a] -> [b] -> [c] -> [d]
zipWith3 z (a : as) (b : bs) (c : cs) =
  z a b c : zipWith3 z as bs cs
zipWith3 _ _ _ _ = []

zipWith4 :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4 = placeholder

zipWith5 :: (a -> b -> c -> d -> e -> f) -> [a] -> [b] -> [c] -> [d] -> [e] -> [f]
zipWith5 = placeholder

zipWith6 :: (a -> b -> c -> d -> e -> f -> g) -> [a] -> [b] -> [c] -> [d] -> [e] -> [f] -> [g]
zipWith6 = placeholder

zipWith7 :: (a -> b -> c -> d -> e -> f -> g -> h) -> [a] -> [b] -> [c] -> [d] -> [e] -> [f] -> [g] -> [h]
zipWith7 = placeholder

unzip :: [(a, b)] -> ([a], [b])
unzip = foldr (\(a, b) ~(as, bs) -> (a : as, b : bs)) ([], [])

unzip3 :: [(a, b, c)] -> ([a], [b], [c])
unzip3 =
  foldr
    (\(a, b, c) ~(as, bs, cs) -> (a : as, b : bs, c : cs))
    ([], [], [])

unzip4 :: [(a, b, c, d)] -> ([a], [b], [c], [d])
unzip4 = placeholder

unzip5 :: [(a, b, c, d, e)] -> ([a], [b], [c], [d], [e])
unzip5 = placeholder

unzip6 :: [(a, b, c, d, e, f)] -> ([a], [b], [c], [d], [e], [f])
unzip6 = placeholder

unzip7 :: [(a, b, c, d, e, f, g)] -> ([a], [b], [c], [d], [e], [f], [g])
unzip7 = placeholder

nub :: (Eq a) => [a] -> [a]
nub = placeholder

delete :: (Eq a) => a -> [a] -> [a]
delete = placeholder

infix 5 \\

(\\) :: (Eq a) => [a] -> [a] -> [a]
(\\) = placeholder

union :: (Eq a) => [a] -> [a] -> [a]
union = placeholder

intersect :: (Eq a) => [a] -> [a] -> [a]
intersect = placeholder

sort :: (Ord a) => [a] -> [a]
sort = placeholder

sortOn :: (Ord b) => (a -> b) -> [a] -> [a]
sortOn = placeholder

insert :: (Ord a) => a -> [a] -> [a]
insert = placeholder

nubBy :: (a -> a -> Bool) -> [a] -> [a]
nubBy = placeholder

deleteBy :: (a -> a -> Bool) -> a -> [a] -> [a]
deleteBy = placeholder

deleteFirstsBy :: (a -> a -> Bool) -> [a] -> [a] -> [a]
deleteFirstsBy = placeholder

unionBy :: (a -> a -> Bool) -> [a] -> [a] -> [a]
unionBy = placeholder

intersectBy :: (a -> a -> Bool) -> [a] -> [a] -> [a]
intersectBy = placeholder

groupBy :: (a -> a -> Bool) -> [a] -> [[a]]
groupBy = placeholder

sortBy :: (a -> a -> Ordering) -> [a] -> [a]
sortBy = placeholder

insertBy :: (a -> a -> Ordering) -> a -> [a] -> [a]
insertBy = placeholder

genericLength :: (Num i) => [a] -> i
genericLength = placeholder

genericTake :: (Integral i) => i -> [a] -> [a]
genericTake = placeholder

genericDrop :: (Integral i) => i -> [a] -> [a]
genericDrop = placeholder

genericSplitAt :: (Integral i) => i -> [a] -> ([a], [a])
genericSplitAt = placeholder

genericIndex :: (Integral i) => [a] -> i -> a
genericIndex = placeholder

genericReplicate :: (Integral i) => i -> a -> [a]
genericReplicate = placeholder
