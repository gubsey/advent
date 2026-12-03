module Advent where

import Control.Exception qualified as Exception
import Data.Char (isSpace)
import Data.Function
import Data.List (dropWhileEnd, elemIndex, group, sort, sortBy, sortOn, tails)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes, fromJust)
import Data.Ord (Down (..), comparing)
import Data.Set qualified as S
import Data.Void
import System.Environment (getArgs)
import System.IO.Unsafe qualified as Unsafe
import Text.Printf (printf)

data Part = P1 | P2 deriving (Eq)

data AdventId = AId Int Int Int
  deriving (Show, Eq, Ord)

esolve y d p =
  case solutions M.!? (y, d, p) of
    Nothing -> fail $ printf "No solution found for %d %d %d" y d p
    Just st -> st <$> readFile (printf "ex%d%02d.txt" y d)

solve y d p =
  case solutions M.!? (y, d, p) of
    Nothing -> fail "no solution found"
    Just st -> st <$> readFile (printf "inp%d%02d.txt" y d)

y2026d1 p =
  show
    . product
    . take 3
    . map (read . snd)
    . byp p sort (sortOn Down)
    . map (\(x : xs) -> (length xs + 1, x))
    . group
    . sort
    . words

y2026d2 part inp = show $ f' 0 pinp 'r'
  where
    cmap = M.fromList $ zip "roygbv" [0 ..]
    td w c = ((== 0) ??. 6) . (`mod` 6) . (-) 6 $ (cmap M.! w) - (cmap M.! c)
    pinp = case part of
      P1 -> trim inp
      P2 -> sortOn (Down . td 'r') $ trim inp
    f' i [] _ = i :: Int
    f' i (c : cs) w = f' (i + td w c) cs c

y2026d3 =
  filter (\((ay, ax1, ax2), (by, bx1, bx2)) -> (ax1, ax2) == (bx1, bx2) && ax2 - ax1 == by - ay)
    . uniquePairs
    . concat
    . zipWith
      ( \y r ->
          map (\(a, b) -> (y, a, b))
            . uniquePairs
            . map fst
            . filter ((== '#') . snd)
            . zip [0 ..]
            $ r
      )
      [0 ..]
    . lines

thing inp =
  sqdsts
    & filter (== [4, 2])
    & length
  where
    trees =
      inp
        & lines
        & zipWith (\y -> zipWith (\x c -> if c == '#' then Just (x, y) else Nothing) [0 ..]) [0 ..]
        & concatMap catMaybes
    unique4s = uniqueCombs 4 trees
    sqdsts =
      unique4s
        & map (map length . group . sort . map (uncurry sqDist) . uniquePairs)

solutions :: M.Map (Int, Int, Int) (String -> String)
solutions =
  M.fromList
    [ ((2026, 1, 1), y2026d1 P1),
      ((2026, 1, 2), y2026d1 P2),
      ((2026, 2, 1), y2026d2 P1),
      ((2026, 2, 2), y2026d2 P2),
      ((2026, 3, 1), show . y2026d3)
    ]

main = do
  [y, d, p] <- map read <$> getArgs
  inp <- getContents
  case solutions M.!? (y, d, p) of
    Nothing -> fail "no solution found"
    Just st -> putStrLn $ st inp

{-# WARNING dbg "remove debug" #-}
dbg x = Unsafe.unsafePerformIO (print x >> return x)

dbgStr s x = Unsafe.unsafePerformIO $ do
  res <- Exception.evaluate x
  putStr (s ++ " > ")
  print res
  return x

dbgShow s x = Unsafe.unsafePerformIO $ do
  res <- Exception.evaluate x
  print s
  print res
  return x

(??) b x y = if b then x else y

(??.) f x i = if f i then x else i

(??>) fb fx i = if fb i then fx i else i

byp p a b = case p of P1 -> a; P2 -> b

trim = dropWhileEnd isSpace . dropWhile isSpace

ignore = const id

-- uniqueCombs _ [] = []
uniqueCombs 0 _ = [[]]
uniqueCombs n xs = [x : rest | (x : ys) <- tails xs, rest <- uniqueCombs (n - 1) ys]

uniquePairs xs = [(x, y) | (x : ys) <- tails xs, y <- ys]

sqDist (x1, y1) (x2, y2) = (x2 - x1) ^ 2 + (y2 - y1) ^ 2

manhattan (a, b) (c, d) = abs (a - c) + abs (b - d)
