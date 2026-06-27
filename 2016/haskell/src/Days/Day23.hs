{-# LANGUAGE LambdaCase #-}
module Days.Day23 (day23a, day23b) where

{------------------------------{ 1st part }------------------------------}

import qualified Data.Map as M
import qualified Data.Vector as V

data Instruction x y z = Cpy x y | Inc x | Dec x | Jnz x y | Tgl x | Mul x y z deriving Show

type Instructions = V.Vector (Instruction String String String)

type Registers = M.Map String Int

day23a :: String -> String
day23a = show . part1 . parseLines . lines

parseLines :: [String] -> (Instructions, Registers)
parseLines xs = (V.fromList $ map (parseInstruction . words) xs
              , M.fromList [("a", 7), ("b", 0), ("c", 0), ("d", 0)])

parseInstruction :: [String] -> Instruction String String String
parseInstruction = \case
   ["cpy", x, y] -> Cpy x y 
   ["jnz", x, y] -> Jnz x y
   ["inc", x]    -> Inc x
   ["dec", x]    -> Dec x
   ["tgl", x]    -> Tgl x
   ["mul", x, y, z] -> Mul x y z
   _ -> error "Impossible"

part1 :: (Instructions, Registers) -> Int
part1 = uncurry (emulate 0)

emulate :: Int -> Instructions -> Registers -> Int
emulate idx is rs
  | isOOB (length is) idx = rs M.! "a"
  | otherwise = emulate idx' is' rs'
  where
    (idx', is', rs') = runInstruction (is V.! idx) idx is rs

isOOB :: Int -> Int -> Bool
isOOB len i = i < 0 || i >= len

runInstruction :: Instruction String String String -> Int -> Instructions -> Registers -> (Int, Instructions, Registers)
runInstruction instr i is rs = case instr of
  (Cpy x y) -> (i + 1, is, cpy rs (getValue rs x) y)
  (Inc x) -> (i + 1, is, inc rs x)
  (Dec x) -> (i + 1, is, dec rs x)
  (Jnz x y) -> let (i', rs') = jnz i rs (getValue rs x) y in (i', is, rs')
  (Tgl x) -> let (is', rs') = tgl i is rs x in (i + 1, is', rs')
  (Mul x y z) -> (i + 1, is, mul rs (getValue rs x) (getValue rs y) z)

getValue :: Registers -> String -> Int
getValue rs x
  | isRegister x = rs M.! x
  | otherwise    = read x

cpy :: Registers -> Int -> String -> Registers
cpy rs x y = M.adjust (const x) y rs

inc :: Registers -> String -> Registers
inc rs x = M.adjust (+1) x rs

dec :: Registers -> String -> Registers
dec rs x = M.adjust (subtract 1) x rs

jnz :: Int -> Registers -> Int -> String -> (Int, Registers)
jnz i rs x y
  | x == 0 = (i + 1, rs)
  | isRegister y = (i + rs M.! y, rs)
  | otherwise = (i + read y, rs)

tgl :: Int -> Instructions -> Registers -> String -> (Instructions, Registers)
tgl i is rs x
  | isTglOOB (length is) i rs x = (is, rs)
  | isOneArg is' = (convertOneArg (i + intX) is' is, rs)
  | isTwoArg is' = (convertTwoArg (i + intX) is' is, rs)
  | otherwise = error "how ?"
  where
    intX = getValue rs x
    is' = is V.! (i + intX)

mul :: Registers -> Int -> Int -> String -> Registers
mul rs x y z = M.adjust (const (x * y)) z rs

isOneArg :: Instruction String String String -> Bool
isOneArg (Inc _) = True
isOneArg (Dec _) = True
isOneArg (Tgl _) = True
isOneArg _       = False

isTwoArg :: Instruction String String String -> Bool
isTwoArg = not . isOneArg

convertOneArg :: Int -> Instruction String String String -> Instructions -> Instructions
convertOneArg i is' is = is V.// [(i, convertOneArg' is')]

convertOneArg' :: Instruction String String String -> Instruction String String String
convertOneArg' (Inc x) = Dec x
convertOneArg' (Dec x) = Inc x
convertOneArg' (Tgl x) = Inc x
convertOneArg' _ = error "impossible"

convertTwoArg :: Int -> Instruction String String String -> Instructions -> Instructions
convertTwoArg i is' is = is V.// [(i, convertTwoArg' is')]

convertTwoArg' :: Instruction String String String -> Instruction String String String
convertTwoArg' (Jnz x y) = Cpy x y
convertTwoArg' (Cpy x y) = Jnz x y
convertTwoArg' _ = error "impossible"

isTglOOB :: Int -> Int -> Registers -> String -> Bool
isTglOOB lim i rs x
  | isRegister x = isOOB lim (i + rs M.! x)
  | otherwise = isOOB lim (i + read x)

isRegister :: String -> Bool
isRegister = flip elem ["a","b","c","d"]

{------------------------------{ 2nd part }------------------------------}

day23b :: String -> String
day23b = show . part2 . parseLines' . lines

parseLines' :: [String] -> (Instructions, Registers)
parseLines' xs = (V.fromList $ map (parseInstruction . words) xs
              , M.fromList [("a", 12), ("b", 0), ("c", 0), ("d", 0)])

-- INFO: I edited my input by hand to add a mul operator.

part2 :: (Instructions, Registers) -> Int
part2 = uncurry (emulate 0)
