{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveLift #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Korigatachi.Types
  ( AddressingMode (..),
    ASMArg (..),
    ASMBinOp,
    ASMTag (..),
    ASMOp,
    Assembly,
    BaseRepresentation (..),
    Bin (..),
    Codegen (..),
    Env (..),
    Gukei (..),
    Hane,
    InfixOp (..),
    Instruction (..),
    IntLike,
    Katteyomi (..),
    Label (..),
    Length (..),
    LogLevel (..),
    Operand (..),
    ReferenceTag (..),
    Resolver (..),
    Shorthand (..),
    Statement (..),
    Statements (..),
    TextLike,
    Token (..),
  )
where

import Data.ByteString qualified as BS
import Data.Sequence qualified as Seq
import Data.Text qualified as T
import Data.Word (Word16, Word32, Word8)
import GHC.Generics qualified as Generic
import Korigatachi.Monad
import Language.Haskell.TH.Syntax (Lift)
import Prelude hiding (break)

-- | An `Operand` represents an argument along with its addressing mode.
data Operand
  = {- | Use the accumulator as an operand. This is only used by the single byte instructions
    `asl`, `rol`, `lsr`, and `ror`. Only an argument of `"A"` can be interpreted as this addressing mode.
    -}
    Accumulator
  | -- | Implied argument, all instructions that don't take an operand (`txa`, `dex`, etc.) use this addressing mode.
    Implied
  | -- | The operand is byte `BB`.
    Immediate Word8
  | -- | X-indexed indirect addressing. acts on the contents of word at address (`LL + X`, `LL + X + 1`), incremented without carry.
    IndirectX Word8
  | -- | Indirect addressing, Y-indexed. acts on the contents of word at address (`LL`, `LL + 1`), incremented by Y with carry.
    IndirectY Word8
  | -- | The operand is the current program counter + the argument as a signed offset.
    Relative Word8
  | -- | The operand is the byte at zeropage address `LL`.
    ZeroPage Word8
  | -- | The operand is the byte at zeropage address `LL`, incremented by X without carry.
    ZeroPageX Word8
  | -- | The operand is the byte at zeropage address `LL`, incremented by Y without carry.
    ZeroPageY Word8
  | -- | The operand is address $HHLL.
    Absolute Word8 Word8
  | -- | The operand is address $HHLL, incremented by X with carry.
    AbsoluteX Word8 Word8
  | -- | The operand is address $HHLL, incremented by Y with carry.
    AbsoluteY Word8 Word8
  | -- | The operand is the contents of word at address $HHLL.
    Indirect Word8 Word8
  | -- | The operand is an expression that has yet to be resolved by the assembler.
    Unresolved T.Text
  deriving (Eq, Ord, Show)

{- | An `AddressingMode` specifies how an argument should be used within the context of the assembler.
| For relevant documentation on what each AddressingMode does, see `Operand`.
-}
data AddressingMode
  = AMAccumulator
  | AMImplied
  | AMImmediate
  | AMIndirectX
  | AMIndirectY
  | AMRelative
  | AMZeroPage
  | AMZeroPageX
  | AMZeroPageY
  | AMAbsolute
  | AMAbsoluteX
  | AMAbsoluteY
  | AMIndirect
  | AMUnresolved
  deriving (Eq)

instance Ord AddressingMode where
  (<=) am1 am2 =
    let addressingModePrecedence :: AddressingMode -> Int
        addressingModePrecedence = \case
          AMIndirectX -> 1
          AMIndirectY -> 2
          AMZeroPageX -> 3
          AMZeroPageY -> 4
          AMRelative -> 5
          AMZeroPage -> 6
          AMAbsolute -> 7
          AMAbsoluteX -> 8
          AMAbsoluteY -> 9
          AMIndirect -> 10
          AMImmediate -> 11
          AMImplied -> 12
          AMAccumulator -> 13
          _ -> maxBound
     in (addressingModePrecedence am1) <= (addressingModePrecedence am2)

instance Show AddressingMode where
  show = \case
    AMIndirectX -> "IndirectX"
    AMIndirectY -> "IndirectY"
    AMZeroPageX -> "ZeroPageX"
    AMZeroPageY -> "ZeroPageY"
    AMRelative -> "Relative"
    AMZeroPage -> "ZeroPage"
    AMAbsolute -> "Absolute"
    AMAbsoluteX -> "AbsoluteX"
    AMAbsoluteY -> "AbsoluteY"
    AMIndirect -> "Indirect"
    AMImmediate -> "Immediate"
    AMImplied -> "Implied"
    AMAccumulator -> "Accumulator"
    AMUnresolved -> "Unresolved"

-- | A statement is a single line of assembly.
data Statement
  = Processor T.Text
  | Include T.Text
  | Byte Word8
  | Word Word16
  | Long Word32
  | TopLevelLabel T.Text
  | Instruct Shorthand Operand
  | Org Word16
  | Reference T.Text ReferenceTag
  | Val T.Text Word
  | Malformed T.Text
  deriving (Show)

data ReferenceTag = RefByte | RefWord | RefLong deriving (Show, Eq)

-- | There is death in the Hane.
type Hane start end return = RWIT Env Katteyomi IO start end return

{- | The first pass is called Assembly. It is meant to be used by the end user
to build assembly programs. Every other pass is something the user does not need to worry
about. The first pass translates the DSL into our internal Seq.Seq Statement.
-}
type Assembly a = Hane Statements Statements a

-- | From the Japanese for "selfish reading". The data structure for the writer.
data Katteyomi = Katteyomi
  { logs :: T.Text,
    codegen :: T.Text
  }
  deriving (Generic.Generic)

instance Semigroup Katteyomi where
  (<>) :: Katteyomi -> Katteyomi -> Katteyomi
  k1 <> k2 = Katteyomi (logs k1 <> logs k2) (codegen k1 <> codegen k2)

instance Monoid Katteyomi where
  mempty :: Katteyomi
  mempty = Katteyomi "" ""

-- | The list of Statement is constructed in order, so the O(1) append helps a ton.
data Statements = Statements{statements :: Seq.Seq Statement}
  deriving (Show)

data Resolver = Resolver
  { resolverStatements :: Seq.Seq Statement,
    resolverLabels :: Seq.Seq Label,
    resolverCodegen :: Seq.Seq Codegen,
    resolverProgramCounter :: Word16,
    resolverPassCount :: Word
  }
  deriving (Show)

data Label
  = Label T.Text Word16
  deriving (Show, Eq)

data Codegen = Codegen
  { indentation :: Word,
    comment :: Maybe T.Text,
    content :: T.Text
  }
  deriving (Show)

data Bin = Bin
  {binOutput :: BS.ByteString}
  deriving (Show)

data Env = Env
  { logLevel :: LogLevel,
    maxROMSize :: Int
  }

data LogLevel = Test | Info | Note | Warn | Crit
  deriving (Eq, Ord)

instance Show LogLevel where
  show Test = "[TEST] "
  show Info = "[INFO] "
  show Note = "[NOTE] "
  show Warn = "[WARN] "
  show Crit = "[CRIT] "

data BaseRepresentation = Binary | Octal | Decimal | Hexadecimal
  deriving (Eq, Ord)

data Length = DCByte | DCWord | DCLong deriving (Show)

-- | Unconstructable. Used to show that an ASMArg looks like an integer.
data IntLike

-- | Unconstructable. Used to show that an ASMArg looks like some text.
data TextLike

data ASMTag tag where
  IntTag :: ASMTag IntLike
  TextTag :: ASMTag TextLike

-- | From the Japanese for "bad shape".
class Gukei a where
  gukei :: ASMTag a

instance Gukei IntLike where
  gukei :: ASMTag IntLike
  gukei = IntTag

instance Gukei TextLike where
  gukei :: ASMTag TextLike
  gukei = TextTag

{- | A type family for adding text and numbers together.
What do you mean "why would you do that"?
-}
type family ASMBinOp a b where
  ASMBinOp IntLike IntLike = IntLike
  ASMBinOp IntLike TextLike = TextLike
  ASMBinOp TextLike IntLike = TextLike
  ASMBinOp TextLike TextLike = TextLike

data ASMArg phantom where
  AAByte :: Word8 -> ASMArg IntLike
  AAWord :: Word16 -> ASMArg IntLike
  AALong :: Word32 -> ASMArg IntLike
  AAInt :: Integer -> ASMArg IntLike
  AAExpr :: T.Text -> ASMArg TextLike

deriving instance Eq (ASMArg a)

instance Semigroup (ASMArg TextLike) where
  (<>) :: ASMArg TextLike -> ASMArg TextLike -> ASMArg TextLike
  (AAExpr e1) <> (AAExpr e2) = AAExpr (e1 <> e2)

type ASMOp = forall a b. (Gukei a, Gukei b) => ASMArg a -> ASMArg b -> ASMArg (ASMBinOp a b)

data Token = LabelToken T.Text | InfixOpToken InfixOp | WordToken Word

data InfixOp = Add | Subtract | Multiply | ShiftLeft | ShiftRight

instance Show InfixOp where
  show Add = "+"
  show Subtract = "-"
  show Multiply = "*"
  show ShiftLeft = "<<"
  show ShiftRight = ">>"

data Instruction = Instruction
  { shorthand :: Shorthand,
    addressingMode :: AddressingMode,
    opcode :: Word8,
    bytes :: Int,
    cycles :: Int,
    description :: T.Text
  }
  deriving (Show)

-- | Mnemomnic shorthand. Contains all commonly recognized legal and illegal instructions.
data Shorthand
  = ADC
  | ANC
  | AND
  | ANE
  | ALR
  | ARR
  | ASL
  | BCC
  | BCS
  | BEQ
  | BIT
  | BMI
  | BNE
  | BPL
  | BRK
  | BVC
  | BVS
  | CLC
  | CLD -- Done.
  | CLI
  | CLV
  | CMP
  | CPX
  | CPY
  | DCP
  | DEC
  | DEX
  | DEY
  | EOR
  | INC
  | INX
  | INY
  | ISC
  | JAM
  | JMP
  | JSR
  | LAS
  | LAX
  | LDA -- Done.
  | LDX -- Done.
  | LDY -- Done.
  | LSR
  | LXA
  | NOP
  | ORA
  | PHA
  | PHP
  | PLA
  | PLP
  | RLA
  | ROL
  | ROR
  | RRA
  | RTI
  | RTS
  | SAX
  | SBC
  | SBX
  | SEC
  | SED
  | SEI -- Done.
  | SHA
  | SHY
  | SLO
  | SRE
  | STA -- Done.
  | STX
  | STY
  | TAS
  | TAX
  | TAY
  | TSX
  | TXA
  | TXS -- Done?
  | TYA
  | UBC
  deriving (Eq, Ord, Show, Enum, Bounded, Lift)
