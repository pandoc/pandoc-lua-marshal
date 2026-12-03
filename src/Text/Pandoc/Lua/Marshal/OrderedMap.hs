{-# LANGUAGE LambdaCase           #-}
{-# LANGUAGE OverloadedStrings    #-}
{- |
Copyright               : © 2021-2026 Albert Krewinkel
SPDX-License-Identifier : MIT
Maintainer              : Albert Krewinkel <tarleb+pandoc@moltkeplatz.de>

Marshaling/unmarshaling functions for string-indexed maps whose keys
are kept in order. Lua tables do not keep the order of their keys, so
the order is recorded separately, in a registry table with weak keys.
-}
module Text.Pandoc.Lua.Marshal.OrderedMap
  ( pushOrderedMap
  , peekOrderedMap
  , pushOrderedPairs
  , peekOrderedPairs
  ) where

import Control.Applicative ((<|>))
import Control.Monad ((<$!>))
import Data.List (nub)
import HsLua
import qualified Data.Map as M
import qualified Data.HashMap.Strict.InsOrd as OM
import qualified Data.Text as T

-- | Push an ordered map as a string-indexed table, recording the order
-- of its keys for 'peekOrderedMap' to restore.
pushOrderedMap :: LuaError e => Pusher e v -> Pusher e (OM.InsOrdHashMap T.Text v)
pushOrderedMap pushVal = pushOrderedPairs pushVal . OM.toList

-- | Retrieve an ordered map from a string-indexed table. Keys whose
-- order was recorded by 'pushOrderedMap' come first, in that order,
-- followed by any other keys in sorted order.
peekOrderedMap :: LuaError e => Peeker e v -> Peeker e (OM.InsOrdHashMap T.Text v)
peekOrderedMap peekVal idx = OM.fromList <$!> peekOrderedPairs peekVal idx

-- | Push a list of key/value pairs as a string-indexed table, recording
-- the order of the keys for 'peekOrderedPairs' to restore.
pushOrderedPairs :: LuaError e => Pusher e v -> Pusher e [(T.Text, v)]
pushOrderedPairs pushVal kvs = do
  pushKeyValuePairs pushText pushVal kvs
  pushKeyOrderTable
  pushvalue (nth 2)
  pushList pushText (map fst kvs)
  rawset (nth 3)
  pop 1

-- | Retrieve a list of key/value pairs from a string-indexed table.
-- Keys whose order was recorded by 'pushOrderedPairs' come first, in
-- that order, followed by any other keys in sorted order.
peekOrderedPairs :: LuaError e => Peeker e v -> Peeker e [(T.Text, v)]
peekOrderedPairs peekVal idx = do
  m <- peekMap peekText peekVal idx
  order <- peekKeyOrder idx
  let known = [ (k, v) | k <- nub order, Just v <- [M.lookup k m] ]
      others = [ (k, v) | (k, v) <- M.toList m, k `notElem` order ]
  return $! known ++ others

-- | The recorded key order of the table at the given index, if any.
peekKeyOrder :: LuaError e => Peeker e [T.Text]
peekKeyOrder idx = cleanup $ do
  absidx <- liftLua $ absindex idx
  liftLua pushKeyOrderTable
  liftLua $ pushvalue absidx
  liftLua (rawget (nth 2)) >>= \case
    TypeTable -> peekList peekText top <|> pure []
    _         -> pure []

-- | Push the registry table that maps tables to the order of their
-- keys. Its keys are weak, so that it does not keep tables alive.
pushKeyOrderTable :: LuaError e => LuaE e ()
pushKeyOrderTable =
  getfield registryindex keyOrderTableName >>= \case
    TypeTable -> pure ()
    _ -> do
      pop 1
      newtable
      newtable
      pushText "k"
      setfield (nth 2) "__mode"
      setmetatable (nth 2)
      pushvalue top
      setfield registryindex keyOrderTableName

keyOrderTableName :: Name
keyOrderTableName = "pandoc.key-order"
