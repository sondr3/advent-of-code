{-# OPTIONS_GHC -Wno-missing-export-lists #-}

module Year.Y25.Day07 where

import AoC (Answer (..), AoC, Year (..), mkAoC)
import Control.DeepSeq (NFData)
import Coordinates (Dir (..), Position, line)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Day (Day (..))
import GHC.Generics (Generic)
import Grid (Grid, findSingle, gridify)
import Parsers (Parser, eolf, symbol)
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L
import Utils (uHead)

data Item = Space | Splitter | Start | Beam
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

pretty :: Item -> Text
pretty Space = "."
pretty Splitter = "^"
pretty Start = "S"
pretty Beam = "|"

type Input = Grid Item

partA :: Input -> Answer
partA xs = Unanswered

partB :: Input -> Answer
partB xs = Unanswered

tachMove :: Position -> Position
tachMove pos = last $ line pos South 3

start :: Grid Item -> Position
start xs = findSingle xs Start

splitters :: Grid Item -> Set Position
splitters xs = Set.fromList (Map.keys $ Map.filter (== Splitter) xs)

parser :: Parser Input
parser = gridify <$> (some . choice) [Space <$ symbol ".", Splitter <$ symbol "^", Start <$ symbol "S"] `sepBy` eolf

day07 :: AoC Input
day07 = mkAoC parser partA partB D7 Y25
