{-# LANGUAGE BinaryLiterals #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RecordWildCards #-}

module Korigatachi.Resolve where

import Data.Sequence qualified as Seq
import Data.Text qualified as T
import Data.Word (Word16)
import Korigatachi.Control qualified as K
import Korigatachi.Monad qualified as K
import Korigatachi.Resolve.Internal qualified as K
import Korigatachi.Types qualified as K
import Witherable
import Prelude hiding (and, read)

resolve :: K.Hane K.Statements K.Resolver ()
resolve = K.do
  (K.Statements statements) <- K.get
  env <- K.ask
  K.put $
    K.Resolver
      { K.resolverStatements = statements,
        K.resolverLabels = Seq.empty,
        K.resolverCodegen = Seq.empty,
        K.resolverProgramCounter = 0,
        K.resolverPassCount = 0
      }
  logPassComplete
  case Seq.length statements > env.maxROMSize of
    True -> K.log K.Crit "Program too big! Not supported yet. Sorry."
    False -> K.do
      codeGenStatementsHane
      pruneStatementsHane
      countStatementsHane >>= resolveStatementsHane

codeGenStatementsHane :: K.Hane K.Resolver K.Resolver ()
codeGenStatementsHane = K.do
  statements <- K.resolverStatements <$> K.get
  codegen <- traverse codeGenHane statements
  K.modify $ \resolver -> resolver{K.resolverCodegen = codegen}

codeGenHane :: K.Statement -> K.Hane K.Resolver K.Resolver K.Codegen
codeGenHane = \case
  K.Processor processor -> K.do
    pure $
      K.Codegen
        { K.indentation = 0,
          K.comment = Nothing,
          K.content = "processor " <> processor
        }
  K.Include include ->
    pure $
      K.Codegen
        { K.indentation = 0,
          K.comment = Nothing,
          K.content = "include " <> include
        }
  K.Byte w8 ->
    pure $
      K.Codegen
        { K.indentation = 2,
          K.comment = Nothing,
          K.content = ".byte " <> (T.show w8)
        }
  K.Word w16 ->
    pure $
      K.Codegen
        { K.indentation = 2,
          K.comment = Nothing,
          K.content = ".word " <> (T.show w16)
        }
  K.Long w32 ->
    pure $
      K.Codegen
        { K.indentation = 2,
          K.comment = Nothing,
          K.content = ".byte " <> (T.show w32)
        }
  K.TopLevelLabel label ->
    pure $
      K.Codegen
        { K.indentation = 0,
          K.comment = Nothing,
          K.content = label
        }
  K.Instruct shorthand operand -> undefined
  K.Org w16 ->
    pure $
      K.Codegen
        { K.indentation = 2,
          K.comment = Nothing,
          K.content = "org " <> (T.show w16)
        }
  K.Reference refText refTag -> undefined
  K.Val valText valWord -> undefined
  K.Malformed malformed -> undefined

resolveStatementsHane :: Seq.Seq K.Statement -> K.Hane K.Resolver K.Resolver ()
resolveStatementsHane statements = K.do
  resolvedStatements <- traverse statementHane statements
  K.modify $ \resolver -> resolver{K.resolverStatements = resolvedStatements}
  logPassComplete

statementHane :: K.Statement -> K.Hane K.Resolver K.Resolver K.Statement
statementHane statement = K.do
  case statement of
    instruct@(K.Instruct sh opr) ->
      case opr of
        K.Unresolved unresolved ->
          K.parseAsOperandHane sh unresolved >>= pure . K.Instruct sh
        _ -> pure instruct
    K.Reference ref refTag ->
      case refTag of
        K.RefLong -> K.parseAsWordHane ref >>= pure . K.Long . fromIntegral
        K.RefWord -> K.parseAsWordHane ref >>= pure . K.Word . fromIntegral
        K.RefByte -> K.parseAsWordHane ref >>= pure . K.Byte . fromIntegral
    s -> pure s

countStatementsHane :: K.Hane K.Resolver K.Resolver (Seq.Seq K.Statement)
countStatementsHane = K.do
  indexedStatements <- (K.resolverStatements <$> K.get) >>= traverse updateProgramCounterHane
  withered <- flip witherM indexedStatements $ \(countedPC, statement) -> case statement of
    K.TopLevelLabel label -> K.do
      K.modify $ \resolver -> resolver{K.resolverLabels = resolver.resolverLabels Seq.|> (K.Label label countedPC)}
      pure Nothing
    s -> pure $ Just s
  logPassComplete
  pure withered

updateProgramCounterHane :: K.Statement -> K.Hane K.Resolver K.Resolver (Word16, K.Statement)
updateProgramCounterHane statement = K.do
  pc <- K.resolverProgramCounter <$> K.get
  K.modify $
    \resolver ->
      resolver
        { K.resolverProgramCounter =
            case statement of
              K.Org w16 -> w16 -- + 1 ???
              _ -> resolver.resolverProgramCounter + (statementSize statement)
        }
  pure (pc, statement) -- I'm not sure if this needs to be the new PC or the old one.
  where
    statementSize :: K.Statement -> Word16
    statementSize = \case
      K.Long _ -> 4
      K.Word _ -> 2
      K.Byte _ -> 1
      K.Reference _ refTag ->
        case refTag of
          K.RefLong -> 4
          K.RefWord -> 2
          K.RefByte -> 1
      K.Instruct _ opr ->
        case opr of
          -- Labels are always 16-bit.
          (K.Absolute _ _; K.AbsoluteX _ _; K.AbsoluteY _ _; K.Indirect _ _; K.Unresolved _) -> 3
          (K.Accumulator; K.Implied) -> 1
          _ -> 2
      _ -> 0

pruneStatementsHane :: K.Hane K.Resolver K.Resolver ()
pruneStatementsHane = K.do
  withered <-
    (K.resolverStatements <$> K.get) K.>>= witherM \statement ->
      case statement of
        K.Processor _ -> pure Nothing
        K.Include _ -> pure Nothing
        K.Val valueName value -> K.do
          K.modify $ \resolver -> resolver{K.resolverLabels = resolver.resolverLabels Seq.|> (K.Label valueName $ fromIntegral value)}
          pure Nothing
        s -> pure $ Just s
  K.modify $ \s -> s{K.resolverStatements = withered}
  logPassComplete

logPassComplete :: K.Hane K.Resolver K.Resolver ()
logPassComplete = K.do
  passCount <- K.resolverPassCount <$> K.get
  K.log K.Info $ "Pass " <> T.show passCount <> " complete."
  K.modify $ \resolver -> resolver{K.resolverPassCount = passCount + 1}
