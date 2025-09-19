{-# LANGUAGE TemplateHaskell #-}

module Sudoku where

import Control.Lens
import Control.Monad.State
import Data.Array
import Data.Set (Set)
import Data.Set qualified as S
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Linear.V2

-- ----------------------------------------------------------------------

type Sq = V2 Int
type Ints = Set Int

data GroupId = Row Int | Col Int | TTT Int Int
    deriving (Eq,Ord,Show)

sqGroups :: Array Sq [GroupId]
sqGroups = listArray (0,8) $ mk <$> [0..8] <*> [0..8] where
    mk r c = [Row r, Col c, TTT (r `div` 3) (c `div` 3)]

groupInts :: Map GroupId Ints
groupInts = flip execState M.empty do
    let ints = Just $ S.fromList [1..9]
    for_ [0..8] \i -> do
        at (Row i) .= ints
        at (Col i) .= ints
    sequence_ [ at (TTT r c) .= ints | r <- [0..2], c <- [0..2] ]

-- ----------------------------------------------------------------------

data Sudoku = Sudoku
    { _squares  :: Map Sq Int
    , _groups   :: Map GroupId Ints
    , _emptysqs :: Set Sq
    } deriving Show
makeLenses ''Sudoku

ppSudoku Sudoku{..} = do
    for_ [0..8] \r -> do
        when (r > 0 && rem r 3 == 0) (putStrLn $ replicate 23 '-')
        for_ [0..8] \c -> do
            when (c > 0 && rem c 3 == 0) (putStr " |")
            putStr " "
            case M.lookup (V2 r c) _squares of
                Nothing -> putStr "_"
                Just i  -> putStr (show i)
        putStrLn ""

emptySudoku = Sudoku M.empty groupInts $ S.fromList $ V2 <$> [0..8] <*> [0..8]

sqInts :: Sudoku -> Sq -> Ints
sqInts Sudoku{..} q = foldl1' S.intersection $ (_groups M.!) <$> (sqGroups ! q)

setSquare :: MonadState Sudoku m => Sq -> Int -> m ()
setSquare q i = do
    emptysqs %= S.delete q
    squares . at q .= Just i
    for_ (sqGroups ! q) \g -> groups . ix g %= S.delete i

readSudoku :: IO Sudoku
readSudoku = flip execStateT emptySudoku $ for_ [0..8] \r -> do
    line <- liftIO getLine
    let ii = read @Int <$> words line
    for_ (zip [0..] ii) \(c,i) -> do
        when (i >= 1 && i <= 9) $ setSquare (V2 r c) i

-- ----------------------------------------------------------------------

dfs z [] = error "No solution??"
dfs z (x@Sudoku{..}:more)
    | S.null _emptysqs = (z,x)
    | otherwise = dfs (z+1) (next <> more)
  where
    next = flip execState x . setSquare q <$> S.elems ints
    (q,ints) =
        minimumBy (comparing $ S.size . snd)
        $ zip <*> map (sqInts x)
        $ S.elems _emptysqs

-- ----------------------------------------------------------------------

sudokuMain :: IO ()
sudokuMain = do
    sudoku <- readSudoku
    let n = 81 - M.size (_squares sudoku)
    putStrLn $ "Puzzle has " <> show n <> " empty squares."
    ppSudoku sudoku
    let (z,answer) = dfs 0 [sudoku]
    putStrLn $ "Puzzle solved in " <> show z <> " iterations."
    ppSudoku answer
