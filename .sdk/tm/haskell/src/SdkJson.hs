-- Self-contained JSON reader building struct `Value` nodes directly (no
-- third-party dependency beyond the `text` boot library). It walks its input
-- once, a run of characters at a time, so a large text parses in linear time
-- without a copy of it.
--
-- Lives in src/ rather than test/ because SdkConfig needs it: above a size
-- threshold the API model is embedded as a JSON text and parsed once at load
-- (sdkgen rung L1) instead of being built as a CV literal. It is still what
-- the struct corpus runner and the entity-fixture tests use.

{-# LANGUAGE LambdaCase #-}

module SdkJson (jsonRead, jsonReadText) where

import Data.Char (chr)
import Data.IORef
import qualified Data.Text as T
import Numeric (readHex)

import VoxgigStruct

jsonRead :: String -> IO Value
jsonRead = jsonReadText . T.pack

-- | Each string in the result is a copy, so none keeps the input reachable.
jsonReadText :: T.Text -> IO Value
jsonReadText t0 = do
  restRef <- newIORef t0
  let peek = fmap fst . T.uncons <$> readIORef restRef
      skip k = modifyIORef' restRef (T.drop k)
      adv = skip 1
      skipWs = modifyIORef' restRef (T.dropWhile (`elem` " \t\n\r"))
      pval = do
        skipWs
        mc <- peek
        case mc of
          Just '{' -> pobj
          Just '[' -> parr
          Just '"' -> VStr <$> pstr
          Just 't' -> skip 4 >> return (VBool True)
          Just 'f' -> skip 5 >> return (VBool False)
          Just 'n' -> skip 4 >> return VNull
          _ -> pnum
      pobj = do
        adv; skipWs
        mc <- peek
        if mc == Just '}' then adv >> emptyMap
        else do
          m <- emptyMap
          let loop = do
                skipWs
                k <- pstr
                skipWs; adv  -- ':'
                v <- pval
                _ <- setprop m (VStr k) v
                skipWs
                c <- peek >>= \case Just ch -> adv >> return ch; Nothing -> return '}'
                if c == ',' then loop else return m
          loop
      parr = do
        adv; skipWs
        mc <- peek
        if mc == Just ']' then adv >> emptyList
        else do
          accRef <- newIORef []
          let loop = do
                v <- pval
                modifyIORef' accRef (v :)
                skipWs
                c <- peek >>= \case Just ch -> adv >> return ch; Nothing -> return ']'
                if c == ',' then loop else do acc <- readIORef accRef; mkList (reverse acc)
          loop
      -- The pieces of a string, last first: runs of plain characters between
      -- the escapes, each a slice of the input until the copy at the end.
      pstr = do
        adv  -- opening quote
        let loop acc = do
              (run, more) <- T.break (\c -> c == '"' || c == '\\') <$> readIORef restRef
              let done rest = do
                    writeIORef restRef rest
                    return (T.copy (T.concat (reverse (run : acc))))
              case T.uncons more of
                Just ('\\', esc) -> case T.uncons esc of
                  Just ('u', hexs) -> do
                    let (hex, rest) = T.splitAt 4 hexs
                    writeIORef restRef rest
                    loop (case readHex (T.unpack hex) of
                      [(code, _)] -> T.singleton (chr code) : run : acc
                      _ -> run : acc)
                  Just (e, rest) -> do
                    writeIORef restRef rest
                    loop (T.singleton (unescape e) : run : acc)
                  Nothing -> cut
                Just (_, rest) -> done rest  -- closing quote
                Nothing -> cut
        loop []
      -- A text that ends inside a string is not a document: a caller reading
      -- a response cut off there must not take the part for the whole.
      cut = ioError (userError "SdkJson: the text ends inside a string")
      unescape = \case
        'n' -> '\n'
        't' -> '\t'
        'r' -> '\r'
        'b' -> '\b'
        'f' -> '\f'
        e -> e
      pnum = do
        (tok, rest) <- T.span (`elem` "0123456789-+.eE") <$> readIORef restRef
        writeIORef restRef rest
        return (VNum (read (T.unpack tok)))
  pval
