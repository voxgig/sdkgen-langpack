-- Self-contained JSON reader building struct `Value` nodes directly (no
-- third-party dependency beyond the `text` boot library). It walks its packed
-- input once, taking each run of plain string characters as one slice, and
-- raises on input that is not JSON.
--
-- Lives in src/ rather than test/ because SdkConfig needs it: above a size
-- threshold the API model is embedded as a JSON text constant and parsed
-- once at load (sdkgen rung L1) instead of being built as a CV literal. It is
-- still what the struct corpus runner and the entity-fixture tests use.

{-# LANGUAGE OverloadedStrings #-}

module SdkJson (jsonRead) where

import Control.Exception (Exception, throwIO)
import Data.Char (chr, digitToInt, isHexDigit)
import Data.IORef
import Data.Maybe (fromMaybe)
import qualified Data.Text as T

import VoxgigStruct

-- The text not read yet, and the whole input, for the offset an error names.
data In = In !(IORef T.Text) !T.Text

-- A type of its own: its name tells text that is not JSON from a body that
-- could not be read.
newtype JsonError = JsonError String

instance Show JsonError where
  show (JsonError what) = what

instance Exception JsonError

-- A byte-order mark may stand before the value.
jsonRead :: T.Text -> IO Value
jsonRead input = do
  ref <- newIORef (fromMaybe input (T.stripPrefix "\xFEFF" input))
  let src = In ref input
  v <- value src
  skipWs src
  r <- readIORef ref
  if T.null r then pure v else failAt src "text after the value"

failAt :: In -> String -> IO a
failAt (In ref input) what = do
  r <- readIORef ref
  throwIO (JsonError ("jsonRead: " ++ what ++ " at offset " ++ show (T.length input - T.length r)))

skipWs :: In -> IO ()
skipWs (In ref _) = modifyIORef' ref (T.dropWhile (`elem` (" \t\n\r" :: String)))

next :: In -> IO (Maybe Char)
next (In ref _) = do
  r <- readIORef ref
  case T.uncons r of
    Just (c, r') -> writeIORef ref r' >> pure (Just c)
    Nothing -> pure Nothing

value :: In -> IO Value
value src@(In ref _) = do
  skipWs src
  r <- readIORef ref
  case T.uncons r of
    Just ('{', r') -> writeIORef ref r' >> object src
    Just ('[', r') -> writeIORef ref r' >> array src
    Just ('"', r') -> writeIORef ref r' >> VStr <$> string src
    Just ('t', _) -> word src "true" (VBool True)
    Just ('f', _) -> word src "false" (VBool False)
    Just ('n', _) -> word src "null" VNull
    Just _ -> number src
    Nothing -> failAt src "input ends where a value belongs"

word :: In -> T.Text -> Value -> IO Value
word src@(In ref _) w v = do
  r <- readIORef ref
  case T.stripPrefix w r of
    Just r' -> writeIORef ref r' >> pure v
    Nothing -> failAt src ("not a value, where " ++ T.unpack w ++ " begins")

number :: In -> IO Value
number src@(In ref _) = do
  r <- readIORef ref
  let (tok, r') = T.span (`elem` ("0123456789-+.eE" :: String)) r
  case reads (T.unpack tok) of
    [(d, "")] -> writeIORef ref r' >> pure (VNum d)
    _ -> failAt src "not a value"

object :: In -> IO Value
object src@(In ref _) = do
  m <- emptyMap
  skipWs src
  r <- readIORef ref
  case T.uncons r of
    Just ('}', r') -> writeIORef ref r' >> pure m
    _ -> do
      let loop = do
            skipWs src
            open <- next src
            k <- if Just '"' == open then string src else failAt src "a key that is not a string"
            skipWs src
            colon <- next src
            if Just ':' == colon then pure () else failAt src "no colon after a key"
            v <- value src
            _ <- setprop m (VStr k) v
            skipWs src
            sep <- next src
            case sep of
              Just ',' -> loop
              Just '}' -> pure m
              _ -> failAt src "an object not closed"
      loop

array :: In -> IO Value
array src@(In ref _) = do
  skipWs src
  r <- readIORef ref
  case T.uncons r of
    Just (']', r') -> writeIORef ref r' >> emptyList
    _ -> do
      let loop acc = do
            v <- value src
            skipWs src
            sep <- next src
            case sep of
              Just ',' -> loop (v : acc)
              Just ']' -> mkList (reverse (v : acc))
              _ -> failAt src "an array not closed"
      loop []

-- The string after its opening quote, up to and past its closing one.
string :: In -> IO T.Text
string src@(In ref _) = go []
  where
    go acc = do
      r <- readIORef ref
      let (run, r') = T.break (\c -> '"' == c || '\\' == c) r
          acc' = if T.null run then acc else run : acc
      case T.uncons r' of
        Just ('"', r'') -> writeIORef ref r'' >> pure (T.concat (reverse acc'))
        Just (_, r'') -> do
          writeIORef ref r''
          c <- escaped src
          go (T.singleton c : acc')
        Nothing -> failAt src "input ends inside a string"

escaped :: In -> IO Char
escaped src = do
  e <- next src
  case e of
    Just '"' -> pure '"'
    Just '\\' -> pure '\\'
    Just '/' -> pure '/'
    Just 'n' -> pure '\n'
    Just 't' -> pure '\t'
    Just 'r' -> pure '\r'
    Just 'b' -> pure '\b'
    Just 'f' -> pure '\f'
    Just 'u' -> unicode src
    Just c -> failAt src ("an escape \\" ++ [c] ++ " that JSON has not")
    Nothing -> failAt src "input ends inside an escape"

-- A high surrogate joins the low one escaped after it; any other surrogate
-- stands alone and reads as U+FFFD.
unicode :: In -> IO Char
unicode src@(In ref _) = do
  hi <- hex4 src
  if hi < 0xD800 || hi > 0xDFFF then pure (chr hi)
  else if hi > 0xDBFF then pure '\xFFFD'
  else do
    r <- readIORef ref
    case T.stripPrefix "\\u" r of
      Just r' | T.all isHexDigit (T.take 4 r') && 4 == T.length (T.take 4 r') ->
        let lo = T.foldl' (\n c -> n * 16 + digitToInt c) 0 (T.take 4 r')
        in if lo >= 0xDC00 && lo <= 0xDFFF
             then do
               writeIORef ref (T.drop 4 r')
               pure (chr (0x10000 + (hi - 0xD800) * 0x400 + (lo - 0xDC00)))
             else pure '\xFFFD'
      _ -> pure '\xFFFD'

hex4 :: In -> IO Int
hex4 src@(In ref _) = do
  r <- readIORef ref
  let digits = T.take 4 r
  if 4 > T.length digits then failAt src "input ends inside a \\u escape"
  else if not (T.all isHexDigit digits) then failAt src "a \\u escape that is not four hex digits"
  else do
    writeIORef ref (T.drop 4 r)
    pure (T.foldl' (\n c -> n * 16 + digitToInt c) 0 digits)
