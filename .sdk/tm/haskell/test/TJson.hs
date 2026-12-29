-- The JSON reader: \u escapes, surrogate pairs and input that is not JSON.

{-# LANGUAGE OverloadedStrings #-}
module TJson (tests) where

import Control.Exception (SomeException, try)
import qualified Data.Text as T

import VoxgigStruct (Value (..), listItems, readMap)
import SdkHelpers (getp)
import SdkJson (jsonRead)
import Testutil

-- The string a document holds, or Nothing where it holds something else.
readsAs :: T.Text -> IO (Maybe T.Text)
readsAs src = do
  v <- jsonRead src
  pure (case v of VStr t -> Just t; _ -> Nothing)

refused :: T.Text -> IO Bool
refused src = do
  r <- try (jsonRead src) :: IO (Either SomeException Value)
  pure (either (const True) (const False) r)

tests :: Counters -> IO ()
tests c = do
  runTest c "json.surrogate_pair_is_one_character" $
    (== Just "\x1F600") <$> readsAs "\"\\ud83d\\ude00\""

  runTest c "json.surrogate_pair_in_upper_case_hex" $
    (== Just "a\x1D11E\&b") <$> readsAs "\"a\\uD834\\uDD1Eb\""

  runTest c "json.lone_high_surrogate_is_replacement" $
    (== Just "\xFFFD\&x") <$> readsAs "\"\\ud83dx\""

  runTest c "json.lone_low_surrogate_is_replacement" $
    (== Just "\xFFFD") <$> readsAs "\"\\ude00\""

  runTest c "json.high_surrogate_before_another_escape" $
    (== Just "\xFFFD\&A") <$> readsAs "\"\\ud83d\\u0041\""

  runTest c "json.escapes_and_raw_text" $
    (== Just "q\"b\\s/n\nt\tr\rb\bf\f\xE9\x2603") <$>
      readsAs "\"q\\\"b\\\\s\\/n\\nt\\tr\\rb\\bf\\f\\u00e9\x2603\""

  runTest c "json.escape_not_four_hex_digits_is_refused" $ refused "\"\\uZZZZ\""
  runTest c "json.escape_with_a_non_hex_digit_is_refused" $ refused "\"\\u12G4\""
  runTest c "json.input_ending_inside_an_escape_is_refused" $ refused "\"\\u12"
  runTest c "json.input_ending_after_a_backslash_is_refused" $ refused "\"ab\\"
  runTest c "json.unterminated_string_is_refused" $ refused "\"abc"
  runTest c "json.unknown_escape_is_refused" $ refused "\"\\x41\""
  runTest c "json.misspelt_literal_is_refused" $ refused "[tru]"
  runTest c "json.unclosed_object_is_refused" $ refused "{\"a\": 1"
  runTest c "json.text_after_the_value_is_refused" $ refused "{} x"

  runTest c "json.one_byte_order_mark_before_the_value_is_no_part_of_it" $
    (&&) <$> ((== Just "a") <$> readsAs "\xFEFF\"a\"") <*> refused "\xFEFF\xFEFF\"a\""

  runTest c "json.nested_document_reads_whole_in_order" $ do
    v <- jsonRead "{ \"b\": [1, -2.5e1, true, false, null], \"a\": {\"c\": \"d\"}, \"\x2603\": \"\" }"
    ks <- case v of VMap m -> map fst <$> readMap m; _ -> pure []
    items <- getp v "b" >>= listItems
    d <- getp v "a" >>= (`getp` "c")
    pure (ks == ["b", "a", "\x2603"] && case (items, d) of
      ([VNum 1, VNum n, VBool True, VBool False, VNull], VStr "d") -> n == -25
      _ -> False)
