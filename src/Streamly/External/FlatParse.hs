-- |
-- Module      : Streamly.External.FlatParse
-- Description : flatparse parsers on streams of byte arrays
-- License     : BSD-3-Clause
--
-- A flatparse parser is fast, but it reads one piece of bytes and cannot
-- stop to wait for more. Bytes that come from a socket or a file come in
-- arrays cut anywhere. The functions here stand between the two: they
-- gather the arrays of a stream until a parser has what it needs, within a
-- size, and give the stream that follows what was parsed.
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- > import FlatParse.Basic qualified as FP
-- > import Streamly.Data.Stream qualified as Stream
-- > import Streamly.External.FlatParse
-- >
-- > -- A decimal number on a line of its own.
-- > line :: FP.Parser () Int
-- > line = FP.anyAsciiDecimalInt <* FP.byteString "\n"
-- >
-- > numbers :: Monad m => Stream.Stream m (Array Word8) -> Stream.Stream m (Either (ParseError ()) Int)
-- > numbers = parseMany 100 line
--
-- = What the parsers must be like
--
-- Two ways to gather the input, two requirements:
--
-- * 'parseBreak' tries the parser again each time more bytes have come. A
--   failure ('FP.Fail') is taken to mean that the input is not all there
--   yet, so the parser __must fail on every proper prefix of what it
--   accepts__: it must end on something that tells its end, such as a
--   delimiter. A parser that succeeds early, like \"some digits\", would
--   stop at the end of an array with more digits to come. An error
--   ('FP.Err', as 'FP.cut' and 'FP.err' make) stops at once: use one where
--   no further byte can help. The input is parsed again from its start at
--   each attempt, which is cheap for what fits in a few arrays, and
--   wasteful for long inputs.
--
-- * 'parseBreakOn' waits for a delimiter and runs the parser once, on the
--   bytes up to it. The parser need not fail on prefixes, and nothing is
--   parsed twice, but the delimiter must not occur inside what is parsed.
--
-- A flatparse parser cannot be turned into a Streamly @Parser@, to be put
-- together with others: the results here come with the rest of the
-- stream instead, to go on from.
--
-- = Parsers with effects
--
-- Each function has a variant for 'ParserIO', ending in @IO@, which works
-- in any 'MonadIO', and one for 'ParserST', ending in @ST@, which works in
-- 'ST'. 'parseBreak' and 'parseMany' run the parser again from the start
-- of its input each time more arrays have come: __its effects are done
-- again at each attempt__, and those of the attempts that failed are not
-- undone. 'parseBreakOn' and 'parseArray' run it once.
module Streamly.External.FlatParse
  ( -- * Errors
    ParseError (..)

    -- * One piece of input
  , parseArray

    -- * A stream of arrays
  , parseBreak
  , parse
  , parseBreakOn
  , parseMany

    -- * Parsers in IO
  , parseArrayIO
  , parseBreakIO
  , parseIO
  , parseBreakOnIO
  , parseManyIO

    -- * Parsers in ST
  , parseArrayST
  , parseBreakST
  , parseST
  , parseBreakOnST
  , parseManyST
  ) where

import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.ST (ST)
import Data.ByteString (ByteString, breakSubstring, empty)
import Data.ByteString qualified as BS (drop, length, null, splitAt, take)
import Data.Word (Word8)
import FlatParse.Basic (Parser, ParserIO, ParserST, Result (Err, Fail, OK),
                        runParser, runParserIO, runParserST)
import Streamly.Data.Array (Array)
import Streamly.Data.Stream (Stream, unfoldrM)
import Streamly.Data.StreamK (StreamK, cons, fromStream, nil, uncons)
import Streamly.External.ByteString (fromArray, toArray)

-- | Why a parser gave nothing.
data ParseError e
  = -- | The parser failed, and no more input could change that: the
    -- stream had ended.
    Mismatch
  | -- | The parser stopped on an error of its own.
    ParserError e
  | -- | The parser would need more than the bytes allowed: the limit.
    TooLong Int
  deriving stock (Eq, Show)

-- | Run a parser on one array, which holds the whole input. What the
-- parser did not read is left out.
parseArray :: Parser e a -> Array Word8 -> Either (ParseError e) a
parseArray parser array = outcome (runParser parser (fromArray array))

-- | What a parser gave, without the bytes it did not read.
outcome :: Result e a -> Either (ParseError e) a
outcome = \case
  OK found _ -> Right found
  Fail -> Left Mismatch
  Err problem -> Left (ParserError problem)
{-# INLINE outcome #-}

-- | Run a parser on the start of a stream of arrays, and give the stream
-- that follows what it read. The parser is given at most a number of
-- bytes; it is tried again as arrays come, so it must fail on every
-- proper prefix of what it accepts (see the top of this module).
--
-- After a failure the stream given back is the input from its start,
-- nothing lost.
parseBreak :: Monad m => Int -> Parser e a -> StreamK m (Array Word8) -> m (Either (ParseError e) a, StreamK m (Array Word8))
parseBreak limit parser = breakWith limit (pure . runParser parser)
{-# INLINE parseBreak #-}

-- | 'parseBreak', with the function that runs the parser.
breakWith :: Monad m => Int -> (ByteString -> m (Result e a)) -> StreamK m (Array Word8) -> m (Either (ParseError e) a, StreamK m (Array Word8))
breakWith limit run input = do
  (found, left, rest) <- advance limit run empty input
  pure (found, prepend left rest)
{-# INLINE breakWith #-}

-- | Run a parser, by the function given, on bytes already taken from a
-- stream of arrays, followed by that stream: the result, the bytes taken
-- that the parser did not read, and the stream after them. Nothing is
-- copied unless the parser needs bytes of a further array: those left
-- over are a slice of those given. After a failure the bytes given back
-- are all those taken.
advance :: Monad m => Int -> (ByteString -> m (Result e a)) -> ByteString -> StreamK m (Array Word8) -> m (Either (ParseError e) a, ByteString, StreamK m (Array Word8))
advance limit run taken input
  | BS.null taken = gather taken input
  | otherwise = attempt False taken input
  where
    -- Try the parser on what has come so far, no further than the limit.
    attempt atEnd gathered rest =
      let allowed = BS.take limit gathered
       in run allowed >>= \case
            OK found leftover -> pure (Right found, BS.drop (BS.length allowed - BS.length leftover) gathered, rest)
            Err problem -> pure (Left (ParserError problem), gathered, rest)
            Fail
              -- With exactly as many bytes as allowed, whether the input
              -- is too long shows with the next array, or with the end.
              | BS.length gathered > limit -> pure (Left (TooLong limit), gathered, rest)
              | atEnd -> pure (Left Mismatch, gathered, rest)
              | otherwise -> gather gathered rest
    -- More input may help: add the next array that holds something.
    gather gathered rest =
      uncons rest >>= \case
        Nothing -> attempt True gathered nil
        Just (array, further)
          | BS.null bytes -> gather gathered further
          | otherwise -> attempt False (gathered <> bytes) further
          where
            bytes = fromArray array
{-# INLINE advance #-}

-- | Like 'parseBreak', without the stream that follows.
parse :: Monad m => Int -> Parser e a -> StreamK m (Array Word8) -> m (Either (ParseError e) a)
parse limit parser input = fst <$> parseBreak limit parser input

-- | Wait for a delimiter in a stream of arrays, run a parser once on the
-- bytes up to its end, delimiter included, and give the stream that
-- follows. The delimiter is looked for in the first bytes of the stream,
-- no further than a number of them.
--
-- After a failure the stream given back is the input from its start.
parseBreakOn :: Monad m => ByteString -> Int -> Parser e a -> StreamK m (Array Word8) -> m (Either (ParseError e) a, StreamK m (Array Word8))
parseBreakOn delimiter limit parser = breakOnWith delimiter limit (pure . runParser parser)
{-# INLINE parseBreakOn #-}

-- | 'parseBreakOn', with the function that runs the parser.
breakOnWith :: Monad m => ByteString -> Int -> (ByteString -> m (Result e a)) -> StreamK m (Array Word8) -> m (Either (ParseError e) a, StreamK m (Array Word8))
breakOnWith delimiter limit run = gather empty
  where
    gather buffered input = case breakSubstring delimiter (BS.take limit buffered) of
      (before, found)
        | not (BS.null delimiter) && not (BS.null found) ->
            let size = BS.length before + BS.length delimiter
                (block, after) = BS.splitAt size buffered
             in run block >>= \case
                  OK value _ -> pure (Right value, prepend after input)
                  Fail -> pure (Left Mismatch, prepend buffered input)
                  Err problem -> pure (Left (ParserError problem), prepend buffered input)
        | BS.length buffered >= limit -> pure (Left (TooLong limit), prepend buffered input)
        | otherwise ->
            uncons input >>= \case
              Nothing -> pure (Left Mismatch, prepend buffered nil)
              Just (array, rest) -> gather (buffered <> fromArray array) rest
{-# INLINE breakOnWith #-}

-- | Run a parser again and again on a stream of arrays, as 'parseBreak'
-- does, and give what it finds. The stream ends with the input, or after
-- the first error, which is its last element.
parseMany :: Monad m => Int -> Parser e a -> Stream m (Array Word8) -> Stream m (Either (ParseError e) a)
parseMany limit parser = manyWith limit (pure . runParser parser)
{-# INLINE parseMany #-}

-- | 'parseMany', with the function that runs the parser.
manyWith :: Monad m => Int -> (ByteString -> m (Result e a)) -> Stream m (Array Word8) -> Stream m (Either (ParseError e) a)
manyWith limit run = unfoldrM next . Just . (,) empty . fromStream
  where
    -- The bytes taken from the stream and not parsed yet, and the stream
    -- after them: they are kept as they are from one result to the next,
    -- not put back into the stream.
    next Nothing = pure Nothing
    next (Just (taken, input))
      | BS.null taken =
          nonEmpty input >>= \case
            Nothing -> pure Nothing
            Just (bytes, rest) -> result bytes rest
      | otherwise = result taken input
    result taken input =
      advance limit run taken input >>= \case
        (Right found, left, rest) -> pure (Just (Right found, Just (left, rest)))
        (Left problem, _, _) -> pure (Just (Left problem, Nothing))
    -- The first array of the stream that holds something, if any.
    nonEmpty input =
      uncons input >>= \case
        Nothing -> pure Nothing
        Just (array, rest)
          | BS.null bytes -> nonEmpty rest
          | otherwise -> pure (Just (bytes, rest))
          where
            bytes = fromArray array
{-# INLINE manyWith #-}

-- | 'parseArray' for a parser in 'IO'.
parseArrayIO :: MonadIO m => ParserIO e a -> Array Word8 -> m (Either (ParseError e) a)
parseArrayIO parser array = liftIO (outcome <$> runParserIO parser (fromArray array))

-- | 'parseBreak' for a parser in 'IO'. The parser is run again at each
-- attempt, its effects with it.
parseBreakIO :: MonadIO m => Int -> ParserIO e a -> StreamK m (Array Word8) -> m (Either (ParseError e) a, StreamK m (Array Word8))
parseBreakIO limit parser = breakWith limit (liftIO . runParserIO parser)
{-# INLINE parseBreakIO #-}

-- | 'parse' for a parser in 'IO'.
parseIO :: MonadIO m => Int -> ParserIO e a -> StreamK m (Array Word8) -> m (Either (ParseError e) a)
parseIO limit parser input = fst <$> parseBreakIO limit parser input

-- | 'parseBreakOn' for a parser in 'IO'. The parser is run once.
parseBreakOnIO :: MonadIO m => ByteString -> Int -> ParserIO e a -> StreamK m (Array Word8) -> m (Either (ParseError e) a, StreamK m (Array Word8))
parseBreakOnIO delimiter limit parser = breakOnWith delimiter limit (liftIO . runParserIO parser)
{-# INLINE parseBreakOnIO #-}

-- | 'parseMany' for a parser in 'IO'. The parser is run again at each
-- attempt, its effects with it.
parseManyIO :: MonadIO m => Int -> ParserIO e a -> Stream m (Array Word8) -> Stream m (Either (ParseError e) a)
parseManyIO limit parser = manyWith limit (liftIO . runParserIO parser)
{-# INLINE parseManyIO #-}

-- | 'parseArray' for a parser in 'ST'.
parseArrayST :: ParserST s e a -> Array Word8 -> ST s (Either (ParseError e) a)
parseArrayST parser array = outcome <$> runParserST parser (fromArray array)

-- | 'parseBreak' for a parser in 'ST'. The parser is run again at each
-- attempt, its effects with it.
parseBreakST :: Int -> ParserST s e a -> StreamK (ST s) (Array Word8) -> ST s (Either (ParseError e) a, StreamK (ST s) (Array Word8))
parseBreakST limit parser = breakWith limit (runParserST parser)
{-# INLINE parseBreakST #-}

-- | 'parse' for a parser in 'ST'.
parseST :: Int -> ParserST s e a -> StreamK (ST s) (Array Word8) -> ST s (Either (ParseError e) a)
parseST limit parser input = fst <$> parseBreakST limit parser input

-- | 'parseBreakOn' for a parser in 'ST'. The parser is run once.
parseBreakOnST :: ByteString -> Int -> ParserST s e a -> StreamK (ST s) (Array Word8) -> ST s (Either (ParseError e) a, StreamK (ST s) (Array Word8))
parseBreakOnST delimiter limit parser = breakOnWith delimiter limit (runParserST parser)
{-# INLINE parseBreakOnST #-}

-- | 'parseMany' for a parser in 'ST'. The parser is run again at each
-- attempt, its effects with it.
parseManyST :: Int -> ParserST s e a -> Stream (ST s) (Array Word8) -> Stream (ST s) (Either (ParseError e) a)
parseManyST limit parser = manyWith limit (runParserST parser)
{-# INLINE parseManyST #-}

-- | A stream with bytes put back before it.
prepend :: ByteString -> StreamK m (Array Word8) -> StreamK m (Array Word8)
prepend bytes stream
  | BS.null bytes = stream
  | otherwise = cons (toArray bytes) stream
