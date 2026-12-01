module Data.Char
  ( Char,
    isControl,
    isSpace,
    isLower,
    isUpper,
    isAlpha,
    isAlphaNum,
    isPrint,
    isDigit,
    isOctDigit,
    isHexDigit,
    isLetter,
    isMark,
    isNumber,
    isPunctuation,
    isSymbol,
    isSeparator,
    isAscii,
    isLatin1,
    isAsciiUpper,
    isAsciiLower,
    GeneralCategory (..),
    generalCategory,
    toUpper,
    toLower,
    toTitle,
    digitToInt,
    intToDigit,
    ord,
    chr,
    showLitChar,
    lexLitChar,
    readLitChar,
  )
where

import Hazy (generalCategory)
import Hazy.Helper (enumCompare, enumEqual, placeholder)
import Numeric (lexDigits, readDec, showInt)

isControl :: Char -> Bool
isControl = placeholder

isSpace :: Char -> Bool
isSpace = \case
  '\t' -> True
  '\n' -> True
  '\r' -> True
  '\f' -> True
  '\v' -> True
  char | Space <- generalCategory char -> True
  _ -> False

isLower :: Char -> Bool
isLower = placeholder

isUpper :: Char -> Bool
isUpper = placeholder

isAlpha :: Char -> Bool
isAlpha char = case generalCategory char of
  UppercaseLetter -> True
  LowercaseLetter -> True
  TitlecaseLetter -> True
  ModifierLetter -> True
  OtherLetter -> True
  _ -> False

isAlphaNum :: Char -> Bool
isAlphaNum char = case generalCategory char of
  UppercaseLetter -> True
  LowercaseLetter -> True
  TitlecaseLetter -> True
  ModifierLetter -> True
  OtherLetter -> True
  DecimalNumber -> True
  LetterNumber -> True
  OtherNumber -> True
  _ -> False

isPrint :: Char -> Bool
isPrint = placeholder

isDigit :: Char -> Bool
isDigit char = char >= '0' && char <= '9'

isOctDigit :: Char -> Bool
isOctDigit = placeholder

isHexDigit :: Char -> Bool
isHexDigit = placeholder

isLetter :: Char -> Bool
isLetter = placeholder

isMark :: Char -> Bool
isMark = placeholder

isNumber :: Char -> Bool
isNumber = placeholder

isPunctuation :: Char -> Bool
isPunctuation = placeholder

isSymbol :: Char -> Bool
isSymbol = placeholder

isSeparator :: Char -> Bool
isSeparator = placeholder

isAscii :: Char -> Bool
isAscii = placeholder

isLatin1 :: Char -> Bool
isLatin1 = placeholder

isAsciiUpper :: Char -> Bool
isAsciiUpper = placeholder

isAsciiLower :: Char -> Bool
isAsciiLower = placeholder

data GeneralCategory
  = UppercaseLetter
  | LowercaseLetter
  | TitlecaseLetter
  | ModifierLetter
  | OtherLetter
  | NonSpacingMark
  | SpacingCombiningMark
  | EnclosingMark
  | DecimalNumber
  | LetterNumber
  | OtherNumber
  | ConnectorPunctuation
  | DashPunctuation
  | OpenPunctuation
  | ClosePunctuation
  | InitialQuote
  | FinalQuote
  | OtherPunctuation
  | MathSymbol
  | CurrencySymbol
  | ModifierSymbol
  | OtherSymbol
  | Space
  | LineSeparator
  | ParagraphSeparator
  | Control
  | Format
  | Surrogate
  | PrivateUse
  | NotAssigned

deriving instance Enum GeneralCategory

instance Eq GeneralCategory where
  (==) = enumEqual

instance Ord GeneralCategory where
  compare = enumCompare

instance Bounded GeneralCategory where
  minBound = UppercaseLetter
  maxBound = NotAssigned

instance Read GeneralCategory where
  readsPrec _ = readParen False $ \string -> do
    (token, string) <- lex string
    case token of
      "UppercaseLetter" -> [(UppercaseLetter, string)]
      "LowercaseLetter" -> [(LowercaseLetter, string)]
      "TitlecaseLetter" -> [(TitlecaseLetter, string)]
      "ModifierLetter" -> [(ModifierLetter, string)]
      "OtherLetter" -> [(OtherLetter, string)]
      "NonSpacingMark" -> [(NonSpacingMark, string)]
      "SpacingCombiningMark" -> [(SpacingCombiningMark, string)]
      "EnclosingMark" -> [(EnclosingMark, string)]
      "DecimalNumber" -> [(DecimalNumber, string)]
      "LetterNumber" -> [(LetterNumber, string)]
      "OtherNumber" -> [(OtherNumber, string)]
      "ConnectorPunctuation" -> [(ConnectorPunctuation, string)]
      "DashPunctuation" -> [(DashPunctuation, string)]
      "OpenPunctuation" -> [(OpenPunctuation, string)]
      "ClosePunctuation" -> [(ClosePunctuation, string)]
      "InitialQuote" -> [(InitialQuote, string)]
      "FinalQuote" -> [(FinalQuote, string)]
      "OtherPunctuation" -> [(OtherPunctuation, string)]
      "MathSymbol" -> [(MathSymbol, string)]
      "CurrencySymbol" -> [(CurrencySymbol, string)]
      "ModifierSymbol" -> [(ModifierSymbol, string)]
      "OtherSymbol" -> [(OtherSymbol, string)]
      "Space" -> [(Space, string)]
      "LineSeparator" -> [(LineSeparator, string)]
      "ParagraphSeparator" -> [(ParagraphSeparator, string)]
      "Control" -> [(Control, string)]
      "Format" -> [(Format, string)]
      "Surrogate" -> [(Surrogate, string)]
      "PrivateUse" -> [(PrivateUse, string)]
      "NotAssigned" -> [(NotAssigned, string)]
      _ -> []

instance Show GeneralCategory where
  showsPrec _ = \case
    UppercaseLetter -> showString "UppercaseLetter"
    LowercaseLetter -> showString "LowercaseLetter"
    TitlecaseLetter -> showString "TitlecaseLetter"
    ModifierLetter -> showString "ModifierLetter"
    OtherLetter -> showString "OtherLetter"
    NonSpacingMark -> showString "NonSpacingMark"
    SpacingCombiningMark -> showString "SpacingCombiningMark"
    EnclosingMark -> showString "EnclosingMark"
    DecimalNumber -> showString "DecimalNumber"
    LetterNumber -> showString "LetterNumber"
    OtherNumber -> showString "OtherNumber"
    ConnectorPunctuation -> showString "ConnectorPunctuation"
    DashPunctuation -> showString "DashPunctuation"
    OpenPunctuation -> showString "OpenPunctuation"
    ClosePunctuation -> showString "ClosePunctuation"
    InitialQuote -> showString "InitialQuote"
    FinalQuote -> showString "FinalQuote"
    OtherPunctuation -> showString "OtherPunctuation"
    MathSymbol -> showString "MathSymbol"
    CurrencySymbol -> showString "CurrencySymbol"
    ModifierSymbol -> showString "ModifierSymbol"
    OtherSymbol -> showString "OtherSymbol"
    Space -> showString "Space"
    LineSeparator -> showString "LineSeparator"
    ParagraphSeparator -> showString "ParagraphSeparator"
    Control -> showString "Control"
    Format -> showString "Format"
    Surrogate -> showString "Surrogate"
    PrivateUse -> showString "PrivateUse"
    NotAssigned -> showString "NotAssigned"

toUpper :: Char -> Char
toUpper = placeholder

toLower :: Char -> Char
toLower = placeholder

toTitle :: Char -> Char
toTitle = placeholder

digitToInt :: Char -> Int
digitToInt = placeholder

intToDigit :: Int -> Char
intToDigit = placeholder

ord :: Char -> Int
ord = placeholder

chr :: Int -> Char
chr = placeholder

showLitChar :: Char -> ShowS
showLitChar char =
  if isAlphaNum char || char == ' '
    then \string -> char : string
    else \string -> '\\' : showInt (fromEnum char) string

lexLitChar :: ReadS String
lexLitChar = \case
  '\\' : string -> do
    (digits, string) <- lexDigits string
    [('\\' : digits, string)]
  char : string -> [(char : [], string)]
  _ -> []

readLitChar :: ReadS Char
readLitChar = \case
  '\\' : string -> do
    (code, string) <- readDec string
    [(toEnum code, string)]
  c : string -> [(c, string)]
