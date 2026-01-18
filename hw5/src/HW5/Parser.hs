{-# LANGUAGE ImportQualifiedPost #-}

module HW5.Parser (parse) where

import Control.Monad.Combinators
import Control.Monad.Combinators.Expr
import Data.ByteString qualified as BS
import Data.Char (digitToInt)
import Data.Functor.Identity (Identity)
import Data.Text
import Data.Void
import Data.Word (Word8)
import Text.ParserCombinators.ReadP qualified as RP
import HW5.Base
import Data.Char(isAlpha, isAlphaNum)
import Text.Megaparsec hiding (parse)
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L

parse :: String -> Either (ParseErrorBundle String Void) HiExpr
parse = runParser (pExpr <* eof) ""

type Parser = Parsec Void String

pSpace :: Parser ()
pSpace = L.space space1 lineComment blockComment
  where
    lineComment = L.skipLineComment "//"
    blockComment = L.skipBlockComment "/*" "*/"

pLexeme :: Parser a -> Parser a
pLexeme = L.lexeme pSpace

symbol :: String -> Parser String
symbol = L.symbol pSpace

pHiFun :: Parser HiValue
pHiFun =
  HiValueFunction
    <$> choice
      [ HiFunDiv <$ symbol "div",
        HiFunMul <$ symbol "mul",
        HiFunAdd <$ symbol "add",
        HiFunSub <$ symbol "sub",
        HiFunAnd <$ symbol "and",
        HiFunOr <$ symbol "or",
        HiFunLessThan <$ symbol "less-than",
        HiFunGreaterThan <$ symbol "greater-than",
        HiFunEquals <$ symbol "equals",
        HiFunNotLessThan <$ symbol "not-less-than",
        HiFunNotGreaterThan <$ symbol "not-greater-than",
        HiFunNotEquals <$ symbol "not-equals",
        HiFunNot <$ symbol "not",
        HiFunIf <$ symbol "if",
        HiFunLength <$ symbol "length",
        HiFunToUpper <$ symbol "to-upper",
        HiFunToLower <$ symbol "to-lower",
        HiFunReverse <$ symbol "reverse",
        HiFunTrim <$ symbol "trim",
        HiFunList <$ symbol "list",
        HiFunRange <$ symbol "range",
        HiFunFold <$ symbol "fold",
        HiFunPackBytes <$ symbol "pack-bytes",
        HiFunUnpackBytes <$ symbol "unpack-bytes",
        HiFunEncodeUtf8 <$ symbol "encode-utf8",
        HiFunDecodeUtf8 <$ symbol "decode-utf8",
        HiFunZip <$ symbol "zip",
        HiFunUnzip <$ symbol "unzip",
        HiFunSerialise <$ symbol "serialise",
        HiFunDeserialise <$ symbol "deserialise",
        HiFunRead <$ symbol "read",
        HiFunWrite <$ symbol "write",
        HiFunMkDir <$ symbol "mkdir",
        HiFunChDir <$ symbol "cd",
        HiFunParseTime <$ symbol "parse-time",
        HiFunRand <$ symbol "rand",
        HiFunEcho <$ symbol "echo",
        HiFunCount <$ symbol "count",
        HiFunKeys <$ symbol "keys",
        HiFunValues <$ symbol "values",
        HiFunInvert <$ symbol "invert"
      ]

pHiValueNumber :: Parser HiValue
pHiValueNumber = fmap (HiValueNumber . toRational) (L.signed pSpace (pLexeme L.scientific))

pHiValueBool :: Parser HiValue
pHiValueBool = fmap HiValueBool (True <$ symbol "true" <|> False <$ symbol "false")

pHiValueNull :: Parser HiValue
pHiValueNull = HiValueNull <$ symbol "null"

pHiValueString :: Parser HiValue
pHiValueString = do
  _ <- char '"'
  contents <- manyTill L.charLiteral (char '"')
  return $ HiValueString $ pack contents

pAuxHexadecimal :: Parser Word8
pAuxHexadecimal = do
  first <- hexDigitChar
  second <- hexDigitChar
  return $ fromIntegral (digitToInt first * 16 + digitToInt second)

pHiValueBytes :: Parser HiValue
pHiValueBytes = fmap (HiValueBytes . BS.pack) (between (symbol "[#") (symbol "#]") (pAuxHexadecimal `endBy` symbol ""))

pHiAction :: Parser HiValue
pHiAction =
  HiValueAction
    <$> choice
      [ HiActionCwd <$ symbol "cwd",
        HiActionNow <$ symbol "now"
      ]

pHiValue :: Parser HiValue
pHiValue =
  choice
    [ try pHiFun,
      try pHiAction,
      try pHiValueBool,
      try pHiValueNull,
      try pHiValueNumber,
      try pHiValueString,
      try pHiValueBytes
    ]

pHiValueExpr :: Parser HiExpr
pHiValueExpr = fmap HiExprValue pHiValue

pSequential :: Parser HiExpr
pSequential = do
  _ <- pSpace
  f <- choice [try pHiValueExpr, try pListExpr, pDictExpr]
  more f

pApply :: HiExpr -> Parser HiExpr
pApply expr = do
  args <- between (symbol "(") (symbol ")") (pExpr `sepBy` symbol ",")
  return $ HiExprApply expr args

pRun :: HiExpr -> Parser HiExpr
pRun expr = do
  _ <- symbol "!"
  return $ HiExprRun expr

pDotApply :: HiExpr -> Parser HiExpr
pDotApply expr = do
  _ <- RP.char '.'
  identifier <- ((:) <$> RP.satisfy isAlpha <*> many (RP.satisfy isAlphaNum)) `RP.sepBy1` RP.char '-'
  return $ HiExprApply expr [HiExprValue (HiValueString $ intercalate (pack "-") (fmap pack identifier))]

more :: HiExpr -> Parser HiExpr
more expr = do
  _ <- pSpace
  resultMaybe <- optional $ choice [try (pApply expr), try (pRun expr), try (pDotApply expr)]
  case resultMaybe of
    Just result -> more result
    Nothing -> return expr

pBracketedExpr :: Parser HiExpr
pBracketedExpr = between (symbol "(") (symbol ")") pExpr

pListExpr :: Parser HiExpr
pListExpr =
  fmap
    (HiExprApply (HiExprValue (HiValueFunction HiFunList)))
    (between (symbol "[") (symbol "]") (pExpr `sepBy` symbol ","))

pItem :: Parser (HiExpr, HiExpr)
pItem = do
  key <- pExpr
  _ <- symbol ":"
  value <- pExpr
  return (key, value)

pDictExpr :: Parser HiExpr
pDictExpr = fmap HiExprDict (between (symbol "{") (symbol "}") (pItem `sepBy` symbol ","))

pExpr :: Parser HiExpr
pExpr = makeExprParser (choice (fmap try [pSequential, pBracketedExpr, pListExpr, pDictExpr])) table

binary :: String -> HiFun -> ParsecT Void String Identity (HiExpr -> HiExpr -> HiExpr)
binary name f =
  try
    ( do
        _ <- symbol name
        _ <- notFollowedBy (oneOf "=<>!&|")
        return $ \left right ->
          HiExprApply (HiExprValue (HiValueFunction f)) [left, right]
    )

binaryL :: String -> HiFun -> Operator (ParsecT Void String Identity) HiExpr
binaryL name f = InfixL (binary name f)

binaryR :: String -> HiFun -> Operator (ParsecT Void String Identity) HiExpr
binaryR name f = InfixR (binary name f)

binaryN :: String -> HiFun -> Operator (ParsecT Void String Identity) HiExpr
binaryN name f = InfixN (binary name f)

table :: [[Operator Parser HiExpr]]
table =
  [ [ binaryL "*" HiFunMul,
      binaryL "/" HiFunDiv
    ],
    [ binaryL "+" HiFunAdd,
      binaryL "-" HiFunSub
    ],
    [ binaryN ">=" HiFunNotLessThan,
      binaryN "<=" HiFunNotGreaterThan,
      binaryN "<" HiFunLessThan,
      binaryN ">" HiFunGreaterThan,
      binaryN "==" HiFunEquals,
      binaryN "/=" HiFunNotEquals
    ],
    [ binaryR "&&" HiFunAnd
    ],
    [binaryR "||" HiFunOr]
  ]
