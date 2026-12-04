{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QualifiedDo #-}

module Korigatachi.Resolve.Internal where

import Control.Applicative
import Data.Attoparsec.Text qualified as Attoparsec
import Data.Bits
import Data.Char (ord)
import Data.List as List
import Data.Map qualified as Map
import Data.Maybe
import Data.Monoid (Dual (..), Endo (..))
import Data.Text qualified as T
import Data.Tuple (swap)
import Data.Word (Word16, Word8)
import Korigatachi.Assembly.Internal qualified as K
import Korigatachi.Atari.Model qualified as K
import Korigatachi.Control qualified as K
import Korigatachi.Monad qualified as K
import Korigatachi.Types qualified as K

parseAsWordHane :: T.Text -> K.Hane K.Resolver K.Resolver Word
parseAsWordHane text = K.do
  case Attoparsec.parseOnly parseWord text of
    Left _ -> K.log K.Warn "Failed to parse word!" >> pure 0
    Right w -> pure w

parseAsOperandHane :: K.Shorthand -> T.Text -> K.Hane K.Resolver K.Resolver K.Operand
parseAsOperandHane shorthand text =
  case determineAddressingModeByShorthand shorthand text of
    K.AMImplied -> pure K.Implied
    K.AMAccumulator -> pure K.Accumulator
    am -> K.do
      labels <- K.resolverLabels <$> K.get
      case Attoparsec.parseOnly parseExpr text of
        Left _ -> K.log K.Warn "Failed to parse expression!" >> pure K.Implied
        Right tokens -> K.do
          let resolveToken :: K.Token -> Either T.Text K.Token
              resolveToken (K.LabelToken labelToken) =
                maybe (Left "error!") (Right . K.WordToken)
                  $ fmap (\(K.Label _ labelValue) -> fromIntegral labelValue)
                  $ find (\(K.Label labelName _) -> labelName == labelToken) labels
              resolveToken token = Right token
              resolvedTokens :: [K.Token]
              resolvedTokens = (either (const (K.WordToken 0)) id) . resolveToken <$> tokens
          case evaluateExpr resolvedTokens of
            Left e -> K.log K.Warn e >> pure K.Implied
            Right x -> pure $ populate am x

evaluateExpr :: [K.Token] -> Either T.Text Word
evaluateExpr ((K.WordToken word) : []) = Right word
evaluateExpr ((K.WordToken start) : rest) = do
  let paired [] = Right []
      paired [_] = Left "ACHIEVEMENT UNLOCKED: "
      paired (a : b : cs) = ((a, b) :) <$> paired cs
      functionalize (K.InfixOpToken infixOp, K.WordToken wordToken) =
        Right $ Dual (Endo $ \word -> infixOpFunction infixOp word wordToken)
      functionalize (_, _) = Left "Malformed expression: consecutive terms."
  pairs <- paired rest
  fns <- traverse functionalize pairs
  pure $ appEndo (getDual (mconcat fns)) start
evaluateExpr _ = Left "Malformed: Expression doesn't start with word token at eval step."

parseExpr :: Attoparsec.Parser [K.Token]
parseExpr =
  let parseToken =
        Attoparsec.choice
          [ K.LabelToken . T.pack <$> (Attoparsec.many1' Attoparsec.letter),
            K.WordToken <$> parseWord,
            K.InfixOpToken <$> parseInfixOpToken
          ]
      parseInfixOpToken =
        Attoparsec.choice
          [ K.Add <$ (Attoparsec.char '+'),
            K.Subtract <$ (Attoparsec.char '-'),
            K.Multiply <$ (Attoparsec.char '*'),
            K.ShiftLeft <$ (Attoparsec.string "<<"),
            K.ShiftRight <$ (Attoparsec.string ">>")
          ]
   in Attoparsec.many' parseToken <* Attoparsec.endOfInput

isOctalDigit :: Char -> Bool
isOctalDigit c = let w = ord c in w >= 49 && w <= 55

isBinaryDigit :: Char -> Bool
isBinaryDigit c = let w = ord c in w >= 48 && w <= 49

isHexDigit :: Char -> Bool
isHexDigit c =
  let w = ord c
   in (w >= 48 && w <= 57)
        || (w >= 97 && w <= 102)
        || (w >= 65 && w <= 70)

shiftChar :: (Num a, Bits a) => Int -> Int -> Char -> a
shiftChar bits nibbles c
  | w >= 48 && w <= 57 = shiftL (fromIntegral (w - 48)) (nibbles * bits)
  | w >= 97 = shiftL (fromIntegral (w - 87)) (nibbles * bits)
  | otherwise = shiftL (fromIntegral (w - 55)) (nibbles * bits)
  where
    w = ord c

shiftNibble :: (Num a, Bits a) => Int -> Char -> a
shiftNibble = shiftChar 4

shiftTriade :: (Num a, Bits a) => Int -> Char -> a
shiftTriade = shiftChar 3

shiftBinary :: (Num a, Bits a) => Int -> Char -> a
shiftBinary = shiftChar 1

hexDigit :: Attoparsec.Parser Char
hexDigit = Attoparsec.satisfy isHexDigit Attoparsec.<?> "hexDigit"

octalDigit :: Attoparsec.Parser Char
octalDigit = Attoparsec.satisfy isOctalDigit Attoparsec.<?> "octalDigit"

binaryDigit :: Attoparsec.Parser Char
binaryDigit = Attoparsec.satisfy isBinaryDigit Attoparsec.<?> "binaryDigit"

parseBaseRepresentation :: Attoparsec.Parser K.BaseRepresentation
parseBaseRepresentation =
  (Attoparsec.string "%" *> pure K.Binary)
    <|> (Attoparsec.string "0" *> pure K.Octal)
    <|> (Attoparsec.string "$" *> pure K.Hexadecimal)
    <|> pure K.Decimal

signed :: (Num a) => Attoparsec.Parser a -> Attoparsec.Parser a
signed p = (negate <$> (Attoparsec.char '-' *> p)) <|> p

-- | There's a lot of duplication between parseWord8 and parseWord16.
parseWord8 :: Attoparsec.Parser Word8
parseWord8 = signed $
  do
    baseRep <- parseBaseRepresentation
    case baseRep of
      K.Hexadecimal -> do
        nibbles <- reverse <$> Attoparsec.many1' hexDigit
        case length nibbles > 2 of
          True -> fail "No way a hexadecimal Word8 has more than two characters."
          False ->
            pure . getIor . foldMap Ior $ zipWith shiftNibble [0 ..] nibbles
      K.Octal -> do
        triades <- reverse <$> Attoparsec.many' octalDigit
        case (null triades, length triades > 3) of
          -- still a weird bug here. 255 in octal is 377. needs a check if the last character is greater than 3.
          (True, _) ->
            pure 0 -- Gets around a single "0" being parsed as the start of an octal instead of the number zero.
          (_, True) ->
            fail "No way an octal Word8 has more than three characters."
          (_, _) ->
            -- No, I don't care about the (True, True) case. Please quit asking.
            pure . getIor . foldMap Ior $ zipWith shiftTriade [0 ..] triades
      K.Binary -> do
        bits <- reverse <$> Attoparsec.many1' binaryDigit
        case length bits > 8 of
          True -> fail "No way a binary Word8 has more than eight bits."
          False ->
            pure . getIor . foldMap Ior $ zipWith shiftBinary [0 ..] bits
      K.Decimal -> Attoparsec.decimal

parseWord :: Attoparsec.Parser Word
parseWord = signed $
  do
    baseRep <- parseBaseRepresentation
    case baseRep of
      K.Hexadecimal -> do
        nibbles <- reverse <$> Attoparsec.many1' hexDigit
        pure . getIor . foldMap Ior $ zipWith shiftNibble [0 ..] nibbles
      K.Octal -> do
        triades <- reverse <$> Attoparsec.many' octalDigit
        if null triades
          then
            pure 0 -- Gets around a single "0" being parsed as the, hey, I already wrote this comment!
          else
            pure . getIor . foldMap Ior $ zipWith shiftTriade [0 ..] triades
      K.Binary -> do
        bits <- reverse <$> Attoparsec.many1' binaryDigit
        pure . getIor . foldMap Ior $ zipWith shiftBinary [0 ..] bits
      K.Decimal -> Attoparsec.decimal

parseWord16 :: Attoparsec.Parser Word16
parseWord16 = fromIntegral <$> parseWord

circumfix :: T.Text -> T.Text -> T.Text -> Bool
circumfix prefix suffix text =
  (prefix `T.isPrefixOf` text) && (suffix `T.isSuffixOf` text)

postfix :: T.Text -> T.Text -> Bool
postfix suffix text =
  suffix `T.isSuffixOf` text

checkAddressingMode :: K.AddressingMode -> (T.Text -> Bool)
checkAddressingMode = \case
  K.AMIndirectX -> liftA2 (||) (circumfix "(" ",x)") (circumfix "(" ",X)")
  K.AMIndirectY -> liftA2 (||) (circumfix "(" "),y") (circumfix "(" "),Y")
  K.AMZeroPageX -> liftA2 (||) (postfix ",x") (postfix ",X")
  K.AMZeroPageY -> liftA2 (||) (postfix ",y") (postfix ",Y")
  K.AMRelative -> const True
  K.AMZeroPage -> const True
  K.AMAbsolute -> const True
  K.AMAbsoluteX -> postfix ",x"
  K.AMAbsoluteY -> postfix ",y"
  K.AMIndirect -> circumfix "(" ")"
  K.AMImmediate -> const True
  K.AMImplied -> const False
  K.AMAccumulator -> (== "A")
  K.AMUnresolved -> const True

stripAddressingMode :: K.AddressingMode -> (T.Text -> T.Text)
stripAddressingMode = \case
  K.AMIndirectX -> T.drop 1 . T.dropEnd 3
  K.AMIndirectY -> T.drop 1 . T.dropEnd 3
  K.AMZeroPageX -> T.dropEnd 2
  K.AMZeroPageY -> T.dropEnd 2
  K.AMAbsoluteX -> T.dropEnd 2
  K.AMAbsoluteY -> T.dropEnd 2
  K.AMIndirect -> T.drop 1 . T.dropEnd 1
  _ -> id

populate :: K.AddressingMode -> Word -> K.Operand
populate am w = case am of
  K.AMIndirect -> uncurry K.Indirect . swap . K.splitWord16 $ fromIntegral w
  K.AMAbsolute -> uncurry K.Absolute . swap . K.splitWord16 $ fromIntegral w
  K.AMAbsoluteX -> uncurry K.AbsoluteX . swap . K.splitWord16 $ fromIntegral w
  K.AMAbsoluteY -> uncurry K.AbsoluteY . swap . K.splitWord16 $ fromIntegral w
  K.AMZeroPage -> K.ZeroPage (fromIntegral w)
  K.AMZeroPageX -> K.ZeroPageX (fromIntegral w)
  K.AMZeroPageY -> K.ZeroPageY (fromIntegral w)
  K.AMIndirectX -> K.IndirectX (fromIntegral w)
  K.AMIndirectY -> K.IndirectY (fromIntegral w)
  K.AMRelative -> K.Relative (fromIntegral w)
  _ -> K.ZeroPage (fromIntegral w)

determineAddressingModeByShorthand :: K.Shorthand -> T.Text -> K.AddressingMode
determineAddressingModeByShorthand sh text =
  fromMaybe K.AMAbsolute
    $ List.find (`checkAddressingMode` text)
    $ K.addressingMode <$> (K.allInstructions Map.! sh)

infixOpFunction :: K.InfixOp -> (Word -> Word -> Word)
infixOpFunction K.Add = (+)
infixOpFunction K.Subtract = (-)
infixOpFunction K.Multiply = (*)
infixOpFunction K.ShiftLeft = \x y -> x .<<. (fromIntegral y)
infixOpFunction K.ShiftRight = \x y -> x .>>. (fromIntegral y)
