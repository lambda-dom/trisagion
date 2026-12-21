{- |
Module: Trisagion.Parsers.Char

Parsers with constraints @'IStream' Char s@.
-}

module Trisagion.Parsers.Char (
    -- * Enumerations.
    Newline (..),
    Sign (..),

    -- * Error types.
    EscapeError (..),
    StringError (..),

    -- * Newline parsers.
    lf,
    cr,
    newline,
    line,

    -- * Whitespace parsers.
    spaces,
    spaces1,
    notSpaces,
    notSpaces1,

    -- * Digit parsers.
    digit,
    digits,
    octalDigit,
    octalDigits,
    hexDigit,
    hexDigits,
    sign,

    -- * Numeric parsers.
    decimal,
    octal,
    hex,
    signed,
    integer,

    -- * Alphanumeric parsers.
    letter,
    word,
    identifier,
    escape,
    string,
    comment,
) where

-- Imports.
-- Prelude hiding.
import Prelude hiding (takeWhile)

-- Base.
import Data.Bifunctor (Bifunctor (..))
import Data.Char (isSpace, isDigit, ord, isLetter, isOctDigit, isHexDigit)
import Data.Ix (Ix)
import Data.List (intersperse)
import Data.Maybe (fromMaybe)
import Data.Void (Void, absurd)

-- non-Hackage libraries.
import Data.MonoPointed (MonoPointed (..))
import Data.MonoFoldable (MonoFoldable (..))

-- Package.
import Trisagion.Utils.Either ((:+:))
import Trisagion.Utils.List (enumDown)
import Trisagion.IStream (IStream)
import Trisagion.Split (Split (..))
import Trisagion.Parser (Parser, throw, catch)
import Trisagion.Parsers.Combinators (optional, manyTill, validate, lookAhead)
import Trisagion.Parsers.IStream (ValidationError (..), InputError (..), matchOne, one, eoi, satisfy)
import Trisagion.Parsers.Split (takeWith, takeWith1)


-- $setup
-- >>> import Trisagion.Parser
-- >>> import Trisagion.Parsers.Combinators
-- >>> import Trisagion.Parsers.IStream


{- | The universal newline type. -}
data Newline
    = LF                                -- ^ Unix end of line.
    | CR                                -- ^ MacOS end of line. Mainly for backwards compatibility.
    | CRLF                              -- ^ Windows end of line.
    deriving stock (Eq, Ord, Bounded, Enum, Ix, Show)

{- | The sign of a number. -}
data Sign = Negative | Positive
    deriving stock (Eq, Ord, Bounded, Enum, Ix, Show)


{- | The @EscapeError@ error type thrown by the 'escape' parser. -}
data EscapeError
    = EscapeCharError     !Char         -- ^ Error thrown on invalid escape character.
    | EscapeSequenceError !Char         -- ^ Error thrown on invalid escape sequence.
    deriving stock (Eq, Ord, Show)

{- | The @StringError@ error type thrown by the 'string' parser. -}
data StringError
    = StartQuoteError   !Char           -- ^ Error thrown on invalid opening quote.
    | EndQuoteError     !Char           -- ^ Error thrown on invalid ending quote.
    | StringEscapeError !EscapeError    -- ^ Error thrown on invalid escape sequence.
    deriving stock (Eq, Ord, Show)


{- | Parse a line feed (character @'\\n'@).

=== __Examples:__

>>> parse lf "\n123"
Right ('\n',"123")

>>> parse lf "0123"
Left (Right (ValidationError '0'))

>>> parse lf ""
Left (Left (InputError 1))
-}
{-# INLINE lf #-}
lf :: IStream Char s => Parser s (InputError :+: ValidationError Char) Char
lf = matchOne '\n'

{- | Parse a carriage return (character @'\\r'@). -}
{-# INLINE cr #-}
cr :: IStream Char s => Parser s (InputError :+: ValidationError Char) Char
cr = matchOne '\r'

{- | Parse a universal newline from the input stream.

=== __Examples:__

>>> parse newline "\n123"
Right (LF,"123")

>>> parse newline "\r123"
Right (CR,"123")

>>> parse newline "\r\n123"
Right (CRLF,"123")

>>> parse newline "\n\r123"
Right (LF,"\r123")

>>> parse newline "123"
Left (Right (ValidationError '1'))

>>> parse newline ""
Left (Left (InputError 1))
-}
{-# INLINE newline #-}
newline :: IStream Char s => Parser s (InputError :+: ValidationError Char) Newline
newline = do
    c <- first Left one
    case c of
        '\n' -> pure LF
        '\r' -> catch (fmap (const CRLF) lf) (const (pure CR))
        _    -> throw $ Right (ValidationError c)

{- | Parse a line from the input stream. The line does not contain the ending newline and can be null.

note(s):

    * Either @'\\n'@ or @"\\r\\n"@ count as a newline; @'\\r'@ does /not/.

=== __Examples:__

>>> parse line "0123\n456"
Right ("0123","456")

>>> parse line "0123\r\n456"
Right ("0123","456")

>>> parse line "01\r23\r456"
Right ("01\r23\r456","")

>>> parse line "0123\n\n456"
Right ("0123","\n456")

>>> parse line "\n456"
Right ("","456")

>>> parse line "456"
Right ("456","")

>>> parse line ""
Left (InputError 1)
-}
{-# INLINEABLE line #-}
line :: forall b s . (MonoPointed Char b, Split Char b s, Monoid b) => Parser s InputError b
line = (foldl' (<>) mempty . intersperse (monopoint '\r')) <$> do
        b <- first absurd eoi
        if b
            then throw $ InputError 1
            else first absurd go
    where
        go :: Parser s Void [b] 
        go = do
            xs      <- takeWith (\ c -> c /= '\n' && c /= '\r')
            endline <- optional newline
            case endline of
                Just CR -> fmap (xs :) go
                _       -> pure [xs]


{- | Parse a, possibly null, prefix of whitespace.

=== __Examples:__

>>> parse spaces "  123"
Right ("  ","123")

>>> parse spaces "\v\f\r\n123"
Right ("\v\f\r\n","123")

>>> parse spaces "0123"
Right ("","0123")

>>> parse spaces ""
Right ("","")
-}
{-# INLINE spaces #-}
spaces :: Split Char b s => Parser s Void b
spaces = takeWith isSpace

{- | Parser a non-null prefix of whitespace.

=== __Examples:__

>>> parse spaces1 "  123"
Right ("  ","123")

>>> parse spaces1 "0123"
Left (Right (ValidationError '0'))
-}
{-# INLINE spaces1 #-}
spaces1 :: Split Char b s => Parser s (InputError :+: ValidationError Char) b
spaces1 = takeWith1 isSpace

{- | Parse a, possibly null, prefix of non-whitespace characters. -}
{-# INLINE notSpaces #-}
notSpaces :: Split Char b s => Parser s Void b
notSpaces = takeWith (not . isSpace)

{- | Parser a non-null prefix of non-whitespace characters. -}
{-# INLINE notSpaces1 #-}
notSpaces1 :: Split Char b s => Parser s (InputError :+: ValidationError Char) b
notSpaces1 = takeWith1 (not . isSpace)


{- | Parse a decimal digit.

=== __Examples:__

>>> parse digit "0123"
Right ('0',"123")

>>> parse digit "a123"
Left (Right (ValidationError 'a'))

>>> parse digit ""
Left (Left (InputError 1))
-}
{-# INLINE digit #-}
digit :: IStream Char s => Parser s (InputError :+: ValidationError Char) Char
digit = satisfy isDigit

{- | Parse a non-empty prefix of decimal digits. -}
{-# INLINE digits #-}
digits :: Split Char b s => Parser s (InputError :+: ValidationError Char) b
digits = takeWith1 isDigit

{- | Parse an octal digit.

=== __Examples:__

>>> parse octalDigit "0123"
Right ('0',"123")

>>> parse octalDigit "8123"
Left (Right (ValidationError '8'))

>>> parse octalDigit ""
Left (Left (InputError 1))
-}
{-# INLINE octalDigit #-}
octalDigit :: IStream Char s => Parser s (InputError :+: ValidationError Char) Char
octalDigit = satisfy isOctDigit

{- | Parse a non-empty prefix of octal digits. -}
{-# INLINE octalDigits #-}
octalDigits :: Split Char b s => Parser s (InputError :+: ValidationError Char) b
octalDigits = takeWith1 isOctDigit

{- | Parse an hexadecimal digit.

=== __Examples:__

>>> parse hexDigit "0123"
Right ('0',"123")

>>> parse hexDigit "a123"
Right ('a',"123")

>>> parse hexDigit "A123"
Right ('A',"123")

>>> parse hexDigit "g123"
Left (Right (ValidationError 'g'))

>>> parse hexDigit ""
Left (Left (InputError 1))
-}
{-# INLINE hexDigit #-}
hexDigit :: IStream Char s => Parser s (InputError :+: ValidationError Char) Char
hexDigit = satisfy isHexDigit

{- | Parse a non-empty prefix of hexadecimal digits. -}
{-# INLINE hexDigits #-}
hexDigits :: Split Char b s => Parser s (InputError :+: ValidationError Char) b
hexDigits = takeWith1 isHexDigit

{- | Parse a number sign.

=== __Examples:__

>>> parse sign "+123"
Right (Positive,"123")

>>> parse sign "-123"
Right (Negative,"123")

>>> parse sign "0123"
Left (Right (ValidationError '0'))

>>> parse sign ""
Left (Left (InputError 1))
-}
{-# INLINE sign #-}
sign :: IStream Char s => Parser s (InputError :+: ValidationError Char) Sign
sign = validate v one
    where
        v :: Char -> ValidationError Char :+: Sign
        v x = case x of
            '-' -> Right Negative
            '+' -> Right Positive
            _   -> Left $ ValidationError x

{- | Parse a positive 'Integer' in decimal format.

note(s):

    * This parser can construct an arbitrarily large 'Integer' which can cause memory exhaustion.

=== __Examples:__

>>> parse decimal "123"
Right (123,"")

>>> parse decimal "1ab"
Right (1,"ab")

>>> parse decimal "00123"
Right (123,"")

>>> parse decimal "abc"
Left (Right (ValidationError 'a'))

>>> parse decimal ""
Left (Left (InputError 1))
-}
{-# INLINEABLE decimal #-}
decimal
    :: (Split Char b s, MonoFoldable Char b)
    => Parser s (InputError :+: ValidationError Char) Integer
decimal = do
        xs <- digits
        let ys = enumDown (pred (monolength xs)) (monotoList xs)
        pure $ foldl' (+) 0 $ uncurry value <$> ys
    where
        value :: Int -> Char -> Integer
        -- Returns implementation-dependent garbage for non-decimal digits.
        value n c = fromIntegral (ord c - ord '0') * 10 ^ n

{- | Parse a positive 'Integer' in octal format.

note(s):

    * This parser can construct an arbitrarily large 'Integer' which can cause memory exhaustion.

=== __Examples:__

>>> parse octal "123"
Right (83,"")

>>> parse octal "1ab"
Right (1,"ab")

>>> parse octal "00123"
Right (83,"")

>>> parse octal "abc"
Left (Right (ValidationError 'a'))

>>> parse octal ""
Left (Left (InputError 1))
-}
{-# INLINEABLE octal #-}
octal
    :: (Split Char b s, MonoFoldable Char b)
    => Parser s (InputError :+: ValidationError Char) Integer
octal = do
        xs <- octalDigits
        let ys = enumDown (pred (monolength xs)) (monotoList xs)
        pure $ foldl' (+) 0 $ uncurry value <$> ys
    where
        value :: Int -> Char -> Integer
        -- Returns implementation-dependent garbage for non-octal digits.
        value n c = fromIntegral (ord c - ord '0') * 8 ^ n

{- | Parse a positive 'Integer' in hexadecimal format.

note(s):

    * This parser can construct an arbitrarily large 'Integer' which can cause memory exhaustion.

=== __Examples:__

>>> parse hex "123"
Right (291,"")

>>> parse hex "1gh"
Right (1,"gh")

>>> parse hex "00123"
Right (291,"")

>>> parse hex "mno"
Left (Right (ValidationError 'm'))

>>> parse hex ""
Left (Left (InputError 1))
-}
{-# INLINEABLE hex #-}
hex
    :: (Split Char b s, MonoFoldable Char b)
    => Parser s (InputError :+: ValidationError Char) Integer
hex = do
        xs <- hexDigits
        let ys = enumDown (pred (monolength xs)) (monotoList xs)
        pure $ foldl' (+) 0 $ uncurry value <$> ys
    where
        value :: Int -> Char -> Integer
        value n c
            | '0' <= c && c <= '9' = fromIntegral (ord c - ord '0') * 16 ^ n
            | 'a' <= c && c <= 'f' = (10 + fromIntegral (ord c - ord 'a')) * 16 ^ n
            -- Returns implementation-dependent garbage for non-hex digits.
            | otherwise            = (10 + fromIntegral (ord c - ord 'A')) * 16 ^ n

{- | Given a parser for a (positive) integral @a@, construct a parser for the signed version. -}
signed
    :: (IStream Char s, Integral a)
    => Parser s e a
    -> Parser s e a
signed p = do
    sgn <- first absurd (fromMaybe Positive <$> optional sign)
    case sgn of
        Negative -> negate <$> p
        Positive -> p

{- | Parse a signed 'Integer' in decimal format.

note(s):

    * This parser can construct an arbitrarily large 'Integer' which can cause memory exhaustion.

=== __Examples:__

>>> parse integer "123"
Right (123,"")

>>> parse integer "00123"
Right (123,"")

>>> parse integer "+123"
Right (123,"")

>>> parse integer "-123"
Right (-123,"")
-}
{-# INLINE integer #-}
integer
    :: (Split Char b s, MonoFoldable Char b)
    => Parser s (InputError :+: ValidationError Char) Integer
integer = signed decimal


{- | Parse a single (unicode) letter. -}
{-# INLINE letter #-}
letter :: IStream Char s => Parser s (InputError :+: ValidationError Char) Char
letter = satisfy isLetter

{- | Parse a word, a non-empty prefix of letters.

=== __Examples:__

>>> parse word "abc  "
Right ("abc","  ")

>>> parse word "abc__  "
Right ("abc","__  ")

>>> parse word "__abc"
Left (Right (ValidationError '_'))

>>> parse word "  __abc"
Left (Right (ValidationError ' '))
-}
{-# INLINE word #-}
word :: Split Char b s => Parser s (InputError :+: ValidationError Char) b
word = takeWith1 isLetter

{- | Parse an identifier.

An identifier is a letter followed by any combination of letters, digits and the characters @\'-\'@
or @\'_\'@.

=== __Examples:__

>>> parse identifier "abc  "
Right ("abc","  ")

>>> parse identifier "abc__  "
Right ("abc__","  ")

>>> parse identifier "__abc"
Left (Right (ValidationError '_'))

>>> parse identifier "  __abc"
Left (Right (ValidationError ' '))
-}
{-# INLINE identifier #-}
identifier :: Split Char b s => Parser s (InputError :+: ValidationError Char) b
identifier = do
        x <- first absurd $ lookAhead letter
        case x of
            Left e  -> throw e
            Right _ -> first absurd $ takeWith p
    where
        p :: Char -> Bool
        p c = isLetter c || isDigit c || '-' == c || '_' == c

{- | Parse an escape sequence.

The escape sequences currently supported are:

+----------+-----+---------------------------+
| Escape   | Ord | Meaning                   |
+==========+=====+===========================+
| @\\t@    | 9   | horizontal tab            |
+----------+-----+---------------------------+
| @\\n@    | 10  | new line                  |
+----------+-----+---------------------------+
| @\\v@    | 11  | vertical tab              |
+----------+-----+---------------------------+
| @\\f@    | 12  | form feed                 |
+----------+-----+---------------------------+
| @\\r@    | 13  | carriage return           |
+----------+-----+---------------------------+
| @\\s@    | 32  | space                     |
+----------+-----+---------------------------+
| @\\\'@   | 39  | single quote              |
+----------+-----+---------------------------+
| @\\\"@   | 34  | double quote              |
+----------+-----+---------------------------+
| @\\\\@   | 92  | character @\'\\\'@        |
+----------+-----+---------------------------+

=== __Examples:__

The examples are run in ghci so the escape character @\'\\\'@ must itself be escaped.

>>> parse escape "\\n"
Right ("\n","")

>>> parse escape "\\s"
Right (" ","")

>>> parse escape "\\\\"
Right ("\\","")

>>> parse escape "s"
Left (Right (EscapeCharError 's'))

>>> parse escape "\\a"
Left (Right (EscapeSequenceError 'a'))

>>> parse escape ""
Left (Left (InputError 1))
-}
{-# INLINE escape #-}
escape
    :: forall b s . (MonoPointed Char b, Split Char b s)
    => Parser s (InputError :+: EscapeError) b
escape = do
        c <- first Left one
        if '\\' /= c
            then throw . Right $ EscapeCharError c
            else validate v one
    where
        v :: Char -> EscapeError :+: b
        v c = case c of
            't'  -> Right (monopoint '\t')
            'n'  -> Right (monopoint '\n')
            'v'  -> Right (monopoint '\v')
            'f'  -> Right (monopoint '\f')
            'r'  -> Right (monopoint '\r')
            's'  -> Right (monopoint ' ')
            '\'' -> Right (monopoint '\'')
            '"'  -> Right (monopoint '"')
            '\\' -> Right (monopoint '\\')
            _    -> Left (EscapeSequenceError c)

{- | Parse a quoted string with escape sequences.

The quote characters are @\'\\\'\'@ and @\'\"\'@. The available escape sequences are the ones
accepted by the 'escape' parser.

note(s):

  * A quoted string does /not/ span multiple lines.

=== __Examples:__

The examples are run in ghci so the escape character @\'\\\'@ must itself be escaped.

>>> parse string "'Quoted string.'"
Right ("Quoted string.","")

>>> parse string "'Quoted string with many \\s\\s\\s spaces.'"
Right ("Quoted string with many     spaces.","")

>>> parse string "'Quoted string with many\\s\\s\\sspaces and one \\\'\\\\\\\' escape character.'"
Right ("Quoted string with many   spaces and one '\\' escape character.","")
-}
{-# INLINEABLE string #-}
string
    :: forall b s . (MonoPointed Char b, Split Char b s, Monoid b)
    => Parser s (InputError :+: StringError) b
string = do
        c      <- startQuote
        blocks <- manyTill (endQuote c) (catch escapeSequence (const $ block c))
        pure $ foldl' (<>) mempty blocks
    where
        startQuote :: Parser s (InputError :+: StringError) Char
        startQuote = validate v one
            where
                v :: Char -> StringError :+: Char
                v c = if '\'' == c || '\"' == c
                    then Right c
                    else Left $ StartQuoteError c

        endQuote :: Char -> Parser s (InputError :+: StringError) Char
        endQuote c = validate v one
            where
                v :: Char -> StringError :+: Char
                v d = if c == d
                    then Right c
                    else Left $ EndQuoteError c

        escapeSequence :: Parser s (InputError :+: StringError) b
        escapeSequence = first (fmap StringEscapeError) escape

        block :: Char -> Parser s (InputError :+: StringError) b
        block c = first (fmap f) $ takeWith1 (\ d -> d /= c && d /= '\\' && d /= '\n')
            where
                f :: ValidationError Char -> StringError
                f (ValidationError d) = EndQuoteError d

{- | Parse a line comment.

A line comment starts with @p@ and runs to the end of the line, returning the prefix in-between.

note(s):

    * Either @'\\n'@ or @"\\r\\n"@ count as a newline; @'\\r'@ does /not/.

=== __Examples:__

>>> parse (comment (skip $ matchOne '#')) "#a line comment\r\n code starts here"
Right ("a line comment"," code starts here")
-}
{-# INLINE comment #-}
comment
    :: (Split Char b s, MonoPointed Char b, Monoid b)
    => Parser s e ()                    -- ^ Parser for start of line comment.
    -> Parser s (InputError :+: e) b
comment p = first Right p *> first Left line
