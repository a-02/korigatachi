{-# LANGUAGE BinaryLiterals #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveLift #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Korigatachi.Atari.Types where

import Data.Text qualified as T
import Data.Vector.Sized qualified as Sized
import Data.Word (Word16, Word8)
import GHC.Generics qualified as Generic
-- import Language.Haskell.TH.Syntax (Lift)
import Prelude hiding (break)

data Atari = Atari
  { -- | A whopping 128 bytes of RAM.
    ram :: Memory,
    -- | A 6502 with the last 4 pins cut off. Costs $12 in 1977 money.
    cpu :: MOS6507,
    -- | Read-only memory.
    rom :: Memory4K,
    -- | The TV your Atari is plugged into.
    tv :: TV,
    -- | Television Interface Adapter.
    tia :: TIA,
    {- | Off-the-shelf 6532 Peripheral Interface Adapter.
    Technically, the RAM is controlled by this chip, but
    it's easier to abstract the RAM to a seperate field. -}
    pia :: PIA
  }
  deriving (Generic.Generic)

{- | The Atari 2600 only had 128 bytes of RAM.
Frankly, I'm stunned it even has that much.
We can't even use some of these, maybe some type level
synonym is in order that has a list of fields we can't use.
-}
type Memory = Sized.Vector 128 Word8

data Flags = Flags
  { negative :: Bool,
    overflow :: Bool,
    ignored :: Bool,
    break :: Bool,
    decimal :: Bool,
    interrupt :: Bool,
    zero :: Bool,
    carry :: Bool
  }

data PIA = PIA
  { -- | \$280, Port A; input or output (read or write)
    swcha :: Word8,
    -- | \$281, Port A DDR, 0= input, 1=output
    swacnt :: Word8,
    -- | \$282, Port B; console switches (read only)
    swchb :: Word8,
    -- | \$283, Port B DDR (hardwired as input)
    swbcnt :: Word8,
    -- | \$284, Timer output (read only)
    intim :: Word8,
    -- | \$294, set 1 clock interval (838 nsec/interval)
    tim1t :: Word8,
    -- | \$295, set 8 clock interval (6.7 usec/interval)
    tim8t :: Word8,
    -- | \$296, set 64 clock interval (53.6 usec/interval)
    tim64t :: Word8,
    -- | \$297, set 1024 clock interval (858.2 usec/interval)
    t1024t :: Word8
  }
  deriving (Generic.Generic)

{- | I'm not gonna write out the addresses for all of these here.
Reference the pattern synonyms in Korigatachi.Assembly please.
Or find a copy of the Stella Programming Guide instead.
-}
data TIA = TIA
  { write :: WriteTIA,
    read :: ReadTIA
  }
  deriving (Generic.Generic)

-- No helpful comments for you right now.
data ReadTIA = ReadTIA
  { cxm0p :: Word8,
    cxm1p :: Word8,
    cxp0fb :: Word8,
    cxp1fb :: Word8,
    cxm0fb :: Word8,
    cxm1fb :: Word8,
    cxblpf :: Word8,
    cxppmm :: Word8,
    inpt0 :: Word8,
    inpt1 :: Word8,
    inpt2 :: Word8,
    inpt3 :: Word8,
    inpt4 :: Word8,
    inpt5 :: Word8
  }
  deriving (Generic.Generic)

-- | TIA Write Registers.
data WriteTIA = WriteTIA
  { -- | \$00 - ......1. - vertical sync set-clear
    vsync :: Word8,
    -- | \$01 - 11....1. - vertical blank set-clear
    vblank :: Word8,
    -- | \$02 - strobe - wait for leading edge of horizontal blank
    wsync :: Word8,
    -- | \$03 - strobe - reset horizontal sync counter
    rsync :: Word8,
    -- | number-size player-missile 0
    nusiz0 :: Word8,
    -- | number-size player-missile 1
    nusiz1 :: Word8,
    -- | color-lum player 0
    colup0 :: Word8,
    -- | color-lum player 1
    colup1 :: Word8,
    -- | color-lum playfield
    colupf :: Word8,
    -- | color-lum background
    colubk :: Word8,
    -- | control playfield ball size & collisions
    ctrlpf :: Word8,
    -- | reflect player 0
    refp0 :: Word8,
    -- | reflect player 1
    refp1 :: Word8,
    -- | playfield register byte 0
    pf0 :: Word8,
    -- | playfield register byte 1
    pf1 :: Word8,
    -- | playfield register byte 2
    pf2 :: Word8,
    -- | reset player 0
    resp0 :: Word8,
    -- | reset player 1
    resp1 :: Word8,
    -- | reset missile 0
    resm0 :: Word8,
    -- | reset missile 1
    resm1 :: Word8,
    -- | reset ball
    resbl :: Word8,
    -- | audio control 0
    audc0 :: Word8,
    -- | audio control 1
    audc1 :: Word8,
    -- | audio frequency 0
    audf0 :: Word8,
    -- | audio frequency 1
    audf1 :: Word8,
    -- | audio volume 0
    audv0 :: Word8,
    -- | audio volume 1
    audv1 :: Word8,
    -- | graphics player 0
    grp0 :: Word8,
    -- | graphics player 1
    grp1 :: Word8,
    -- | graphics (enable) missile 0
    enam0 :: Word8,
    -- | graphics (enable) missile 1
    enam1 :: Word8,
    -- | graphics (enable) ball
    enabl :: Word8,
    -- | horizontal motion player 0
    hmp0 :: Word8,
    -- | horizontal motion player 1
    hmp1 :: Word8,
    -- | horizontal motion missile 0
    hmm0 :: Word8,
    -- | horizontal motion missile 1
    hmm1 :: Word8,
    -- | horizontal motion ball
    hmbl :: Word8,
    -- | vertical delay player 0
    vdelp0 :: Word8,
    -- | vertical delay player 1
    vdelp1 :: Word8,
    -- | vertical delay ball
    vdelbl :: Word8,
    -- | reset missile 0 to player 0
    resmp0 :: Word8,
    -- | reset missile 1 to player 1
    resmp1 :: Word8,
    -- | apply horizontal motion
    hmove :: Word8,
    -- | clear horizontal motion registers
    hmclr :: Word8,
    -- | clear collision latches
    cxclr :: Word8
  }
  deriving (Generic.Generic)

data Registers = Registers
  { a :: Word8,
    x :: Word8,
    y :: Word8
  }
  deriving (Generic.Generic)

{- | The Atari and the TV are so intertwined that you can't really have one
without the other.

Technically, counting things on the TV is a mixed radix system.

Frame - Line - HPos have bases Inf, 262, 76.

How many cycles have passed is just
  (Frame * 19912) + (Line * 76) + HPos
-}
data TV = TV
  { frame :: Int,
    section :: Section,
    -- | vertical position, 0-261 for NTSC.
    line :: Int,
    {- | horizontal position, 68 "pixels" of hblank, 160 pixels of color
    one cpu cycle is 3 "pixels", so we get 76 cycles per line. This is 0-indexed. -}
    hPos :: Int,
    region :: Region
  }
  deriving (Generic.Generic)

data Region = NTSC | PAL | SECAM -- we're only supporting NTSC for rn.

-- | Abstract representation of where on the TV screen the beam is.
data Section = VSync | VBlank | HBlank | Color | Overscan

data MOS6507 = MOS6507
  { generalRegisters :: Registers,
    programCounter :: Word16,
    stackPointer :: Word8,
    statusRegister :: Flags,
    cpuCycle :: Int
  }
  deriving (Generic.Generic)

data Memory4K = Memory4K
  { memory4k :: Sized.Vector 4096 Word8,
    focus :: Word16,
    labels :: [MemoryLabel]
  }
  deriving (Generic.Generic)

data MemoryLabel = MemoryLabel
  { labelText :: T.Text,
    labelByte :: Word16
  }
