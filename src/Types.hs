module Types where

newtype Buffer = Buffer (Maybe (ZList Line))
newtype Line = Line String
data ZList = Zlist [a] a [a]
newtype Addr = Int
newtype Range = Range (Addr, Addr)

data ParseRes a = -- or should this be an enum used by writert?
  ParseRes a -- most likely not all of these will be used
  | FailGeneral
  | UnexpectedNUL
  | InvalidMark
  | UnexpectedNL
  | UnmatchedRegex

data ParseRangeRes = ParseRangeRes {
  _prr'd :: Range,
  _prr'on :: Int, -- 0..2
  _prr'semi :: Bool
}
