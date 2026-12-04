{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE Unsafe #-}

module Korigatachi.Assembly.Instruction where

import Korigatachi.Assembly.Instruction.TH
import Korigatachi.Monad qualified as K
import Korigatachi.Types qualified as K
import Prelude hiding (and)

$(instructions)
