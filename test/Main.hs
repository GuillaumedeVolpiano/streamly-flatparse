-- | flatparse parsers on streams of arrays cut anywhere.
module Main (main) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.ST (ST, runST)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS (concat, null, splitAt)
import Data.ByteString.Char8 (pack)
import Data.Functor.Identity (Identity (..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.STRef (modifySTRef', newSTRef, readSTRef)
import Data.Word (Word8)
import FlatParse.Basic (Parser, ParserIO, ParserST, ParserT, anyAsciiDecimalInt,
                        anyWord8, byteStringOf, err, liftST, optional_, skipMany,
                        skipSatisfyAscii, skipSome, word8)
import Streamly.Data.Array (Array)
import Streamly.Data.Stream (fromList, toList)
import Streamly.Data.StreamK (StreamK, fromStream, toStream)
import Streamly.Data.StreamK qualified as StreamK (fromFoldable)
import Streamly.External.ByteString (fromArray, toArray)
import Streamly.External.FlatParse (ParseError (..), parse, parseArray,
                                    parseArrayIO, parseArrayST, parseBreak,
                                    parseBreakIO, parseBreakOn, parseBreakOnIO,
                                    parseBreakOnST, parseBreakST, parseIO,
                                    parseMany, parseManyIO, parseManyST, parseST)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (Positive (..), ioProperty, testProperty, (===))

main :: IO ()
main = defaultMain tests

pieces :: Int -> ByteString -> [ByteString]
pieces size bytes
  | BS.null bytes = []
  | otherwise = let (front, back) = BS.splitAt size bytes in front : pieces size back

-- | Bytes as a stream of arrays of a size.
cut :: Int -> ByteString -> StreamK m (Array Word8)
cut size = StreamK.fromFoldable . map toArray . pieces size

-- | The result of a parse, with the bytes of the stream given back.
broken :: (Either (ParseError e) a, StreamK Identity (Array Word8)) -> (Either (ParseError e) a, ByteString)
broken = runIdentity . brokenIn

-- | 'broken' in any monad.
brokenIn :: Monad m => (Either (ParseError e) a, StreamK m (Array Word8)) -> m (Either (ParseError e) a, ByteString)
brokenIn (outcome, rest) = (,) outcome . BS.concat . map fromArray <$> toList (toStream rest)

-- | A name, a colon, a decimal number and a line feed. A second colon is
-- an error that no further byte can mend.
entry :: ParserT st String (ByteString, Int)
entry = do
  name <- byteStringOf (skipSome (skipSatisfyAscii (\c -> c >= 'a' && c <= 'z')))
  word8 58
  optional_ (word8 58 *> err "two colons")
  value <- anyAsciiDecimalInt
  word8 10
  pure (name, value)

-- | 'entry', counting in IO the times it is run.
countedIO :: (Int -> IO ()) -> ParserIO String (ByteString, Int)
countedIO count = liftIO (count 1) *> entry

-- | 'entry', counting in ST the times it is run.
countedST :: (Int -> ST s ()) -> ParserST s String (ByteString, Int)
countedST count = liftST (count 1) *> entry

-- | Some digits: a parser that succeeds on a prefix of what it accepts.
digits :: Parser () Int
digits = anyAsciiDecimalInt

tests :: TestTree
tests =
  testGroup
    "streamly-flatparse"
    [ testGroup
        "parseArray"
        [ testCase "the whole input in one array" $ do
            parseArray entry (toArray "volume:42\nrest") @?= Right ("volume", 42)
            parseArray entry (toArray "volume:42") @?= Left Mismatch
            parseArray entry (toArray "volume::42\n") @?= Left (ParserError "two colons")
        ]
    , testGroup
        "parseBreak"
        [ testProperty "the result and what follows do not depend on how the bytes are cut" $ \(Positive size) ->
            broken (runIdentity (parseBreak 100 entry (cut size "volume:42\nbalance:7\ntail")))
              === (Right ("volume", 42), "balance:7\ntail")
        , testProperty "a failure gives the whole input back, however it is cut" $ \(Positive size) ->
            broken (runIdentity (parseBreak 100 entry (cut size "Volume:42\n")))
              === (Left Mismatch, "Volume:42\n")
        , testProperty "an error of the parser stops at once, the input given back" $ \(Positive size) ->
            broken (runIdentity (parseBreak 100 entry (cut size "volume::42\nbalance:7\n")))
              === (Left (ParserError "two colons"), "volume::42\nbalance:7\n")
        , testCase "an error stops before the rest of the stream is read" $ do
            let endless = fromStream (fromList (map toArray ("a::" : repeat "x")))
            fst (runIdentity (parseBreak 1000 entry endless)) @?= Left (ParserError "two colons")
        , testProperty "the parser is given no more than the limit, exactly" $ \(Positive size) ->
            let input = "volume:42\nmore"
             in ( fst (runIdentity (parseBreak 10 entry (cut size input)))
                , broken (runIdentity (parseBreak 9 entry (cut size input)))
                )
                  === (Right ("volume", 42), (Left (TooLong 9), input))
        , testCase "input that ends before the parser is done" $ do
            broken (runIdentity (parseBreak 100 entry (cut 3 "volume:4"))) @?= (Left Mismatch, "volume:4")
            broken (runIdentity (parseBreak 100 entry (cut 3 ""))) @?= (Left Mismatch, "")
            -- Exactly as many bytes as allowed, and no more to come.
            broken (runIdentity (parseBreak 8 entry (cut 3 "volume:4"))) @?= (Left Mismatch, "volume:4")
        , testCase "endless input that never fits" $ do
            let endless = fromStream (fromList (map toArray (repeat "abc")))
            fst (runIdentity (parseBreak 50 entry endless)) @?= Left (TooLong 50)
        , testCase "empty arrays are passed over" $
            broken (runIdentity (parseBreak 100 entry (fromStream (fromList (map toArray ["", "vol", "", "ume:4", "", "2\nx"])))))
              @?= (Right ("volume", 42), "x")
        , testCase "a parser that succeeds on a prefix stops too early: what the documentation warns of" $ do
            fst (runIdentity (parseBreak 100 digits (cut 2 "12345 "))) @?= Right 12
            fst (runIdentity (parseBreak 100 digits (cut 100 "12345 "))) @?= Right 12345
        , testCase "parse gives the result alone" $
            runIdentity (parse 100 entry (cut 4 "volume:42\n")) @?= Right ("volume", 42)
        ]
    , testGroup
        "parseBreakOn"
        [ testProperty "the parser runs on the bytes up to the delimiter, however they are cut" $ \(Positive size) ->
            broken (runIdentity (parseBreakOn "\r\n\r\n" 100 (byteStringOf (skipMany anyWord8) :: Parser () ByteString) (cut size "a: b\r\nc: d\r\n\r\nbody")))
              === (Right "a: b\r\nc: d\r\n\r\n", "body")
        , testCase "a parser that succeeds on a prefix is safe here" $
            broken (runIdentity (parseBreakOn " " 100 digits (cut 2 "12345 678"))) @?= (Right 12345, "678")
        , testProperty "no delimiter within the limit, or before the end" $ \(Positive size) ->
            ( broken (runIdentity (parseBreakOn "\n\n" 5 digits (cut size "123456\n\n")))
            , broken (runIdentity (parseBreakOn "\n\n" 100 digits (cut size "123456\n")))
            )
              === ((Left (TooLong 5), "123456\n\n"), (Left Mismatch, "123456\n"))
        , testCase "a delimiter that ends exactly at the limit is found" $
            broken (runIdentity (parseBreakOn "\n\n" 5 digits (cut 2 "123\n\nx"))) @?= (Right 123, "x")
        , testCase "a parser that fails, or errs, on the block gives the input back" $ do
            broken (runIdentity (parseBreakOn "\n" 100 entry (cut 3 "Volume:1\nx"))) @?= (Left Mismatch, "Volume:1\nx")
            broken (runIdentity (parseBreakOn "\n" 100 entry (cut 3 "volume::1\nx"))) @?= (Left (ParserError "two colons"), "volume::1\nx")
        ]
    , testGroup
        "parseMany"
        [ testProperty "every entry of a stream, however it is cut" $ \(Positive size) ->
            let input = BS.concat [pack ("name:" <> show n <> "\n") | n <- [1 .. 50 :: Int]]
             in runIdentity (toList (parseMany 100 entry (toStream (cut size input))))
                  === [Right ("name", n) | n <- [1 .. 50]]
        , testCase "the first error is the last element" $
            runIdentity (toList (parseMany 100 entry (toStream (cut 4 "a:1\nb::2\nc:3\n"))))
              @?= [Right ("a", 1), Left (ParserError "two colons")]
        , testCase "input cut short ends on a mismatch, and empty input gives nothing" $ do
            runIdentity (toList (parseMany 100 entry (toStream (cut 4 "a:1\nb:")))) @?= [Right ("a", 1), Left Mismatch]
            runIdentity (toList (parseMany 100 entry (toStream (cut 4 "")))) @?= []
        , testProperty "an entry longer than the limit is the last element, however the stream is cut" $ \(Positive size) ->
            runIdentity (toList (parseMany 8 entry (toStream (cut size "a:1\nb:2\nvolume:30\nc:3\n"))))
              === [Right ("a", 1), Right ("b", 2), Left (TooLong 8)]
        ]
    , testGroup
        "in IO"
        [ testProperty "parseBreakIO gives what parseBreak gives, however the bytes are cut" $ \(Positive size) ->
            ioProperty $ do
              let input = "volume:42\nbalance:7\ntail"
              found <- parseBreakIO 100 entry (cut size input) >>= brokenIn
              pure (found === broken (runIdentity (parseBreak 100 entry (cut size input))))
        , testCase "the parser and its effects are run again at each array, and once by parseBreakOnIO" $ do
            runs <- newIORef (0 :: Int)
            let counted = countedIO (\n -> modifyIORef' runs (+ n))
            found <- parseBreakIO 100 counted (cut 4 "volume:42\nx") >>= brokenIn
            found @?= (Right ("volume", 42), "x")
            (readIORef runs >>= (@?= 3))
            onDelimiter <- parseBreakOnIO "\n" 100 counted (cut 4 "volume:42\nx") >>= brokenIn
            onDelimiter @?= (Right ("volume", 42), "x")
            (readIORef runs >>= (@?= 4))
        , testCase "parseManyIO, parseIO and parseArrayIO" $ do
            many <- toList (parseManyIO 100 entry (toStream (cut 4 "a:1\nb::2\nc:3\n")))
            many @?= [Right ("a", 1), Left (ParserError "two colons")]
            (parseIO 100 entry (cut 4 "volume:42\n") >>= (@?= Right ("volume", 42)))
            (parseArrayIO entry (toArray "volume:42") >>= (@?= Left Mismatch))
        ]
    , testGroup
        "in ST"
        [ testProperty "parseBreakST gives what parseBreak gives, however the bytes are cut" $ \(Positive size) ->
            let input = "volume:42\nbalance:7\ntail"
             in runST (parseBreakST 100 entry (cut size input) >>= brokenIn)
                  === broken (runIdentity (parseBreak 100 entry (cut size input)))
        , testCase "the parser and its effects are run again at each array, and once by parseBreakOnST" $
            runST
              ( do
                  runs <- newSTRef (0 :: Int)
                  let counted = countedST (\n -> modifySTRef' runs (+ n))
                  found <- parseBreakST 100 counted (cut 4 "volume:42\nx") >>= brokenIn
                  afterBreak <- readSTRef runs
                  onDelimiter <- parseBreakOnST "\n" 100 counted (cut 4 "volume:42\nx") >>= brokenIn
                  afterBreakOn <- readSTRef runs
                  pure (found, afterBreak, onDelimiter, afterBreakOn)
              )
              @?= ((Right ("volume", 42), "x"), 3, (Right ("volume", 42), "x"), 4)
        , testCase "parseManyST, parseST and parseArrayST" $
            runST
              ( (,,)
                  <$> toList (parseManyST 100 entry (toStream (cut 4 "a:1\nb::2\nc:3\n")))
                  <*> parseST 100 entry (cut 4 "volume:42\n")
                  <*> parseArrayST entry (toArray "volume:42")
              )
              @?= ([Right ("a", 1), Left (ParserError "two colons")], Right ("volume", 42), Left Mismatch)
        ]
    ]
