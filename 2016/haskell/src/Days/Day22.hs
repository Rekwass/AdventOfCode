module Days.Day22 (day22a, day22b) where

import Linear (V2 (V2))
import Data.List.Split (splitOn)

{------------------------------{ 1st part }------------------------------}

type Node = (Point, Used, Avail)
type Point = V2 Int
type Used = Int
type Avail = Int

day22a :: String -> String
day22a = show . part1 . parseLines . lines

parseLines :: [String] -> [Node]
parseLines = go . drop 2
  where
    go [] = []
    go (l:ls) = (p, u, a) : go ls
      where
        [path, _, us, as, _] = words l
        [_, xs, ys] = splitOn "-" path
        x = read $ drop 1 xs
        y = read $ drop 1 ys
        p = V2 y x
        u = read $ init us
        a = read $ init as

part1 :: [Node] -> Int
part1 = length . validPair

validPair :: [Node] -> [Node]
validPair ns = [n1 | n1@(_, u1, _) <- ns, u1 > 0, n2@(_, _, a2) <- ns, n1 /= n2, u1 <= a2]

{------------------------------{ 2nd part }------------------------------}

day22b :: String -> String
day22b = show . part2 . parseLines . lines

part2 :: [Node] -> Int
part2 = undefined
