module Advent where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, elemIndex, group, sort, sortBy, sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (fromJust)
import Data.Ord (Down (..), comparing)
import System.Environment (getArgs)
import System.IO.Unsafe qualified as Unsafe
import Text.Printf (printf)

data Part = P1 | P2 deriving (Eq)

data AdventId = AId Int Int Int
  deriving (Show, Eq, Ord)

esolve y d p =
  case solutions M.!? AId y d p of
    Nothing -> fail $ printf "No solution found for %d %d %d" y d p
    Just st -> st <$> readFile (printf "ex%d%02d.txt" y d)

solve y d p =
  case solutions M.!? AId y d p of
    Nothing -> fail "no solution found"
    Just st -> st <$> readFile (printf "inp%d%02d.txt" y d)

y2026d2 part inp = show $ f' 0 pinp 'r'
  where
    cmap = dbg $ M.fromList $ dbg $ zip "roygbv" [0 ..]
    td w c = ((== 0) ??. 6) . (`mod` 6) . (-) 6 $ (cmap M.! w) - (cmap M.! c)
    pinp = case part of
      P1 -> trim inp
      P2 -> sortOn (Down . td 'r') $ trim inp
    f' i [] _ = i :: Int
    f' i (c : cs) w = f' (i + td w c) cs c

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

solutions =
  M.fromList
    [ (AId 2026 1 1, y2026d1 P1),
      (AId 2026 1 2, y2026d1 P2),
      (AId 2026 2 1, y2026d2 P1),
      (AId 2026 2 2, y2026d2 P2)
    ]

main = do
  [y, d, p] <- map read <$> getArgs
  inp <- getContents
  case solutions M.!? AId y d p of
    Nothing -> fail "no solution found"
    Just st -> putStrLn $ st inp

{-# WARNING dbg "remove debug" #-}
dbg x = Unsafe.unsafePerformIO (print x >> return x)

dbgStr s x = Unsafe.unsafePerformIO (putStr (s ++ " > ") >> print x >> return x)

(??) b x y = if b then x else y

(??.) f x i = if f i then x else i

(??>) fb fx i = if fb i then fx i else i

byp p a b = case p of P1 -> a ; P2 -> b

trim = dropWhileEnd isSpace . dropWhile isSpace

ignore a b = b
