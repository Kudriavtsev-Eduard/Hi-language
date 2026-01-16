{-# LANGUAGE ImportQualifiedPost #-}

module HW5.Parser (parse) where

import Control.Monad.Combinators
import Control.Monad.Combinators.Expr
import Data.Functor.Identity (Identity)
import Data.Text
import Data.Void
import HW5.Base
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

pHiFun :: Parser HiFun
pHiFun =
  choice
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
      HiFunFold <$ symbol "fold"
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

pHiValue :: Parser HiValue
pHiValue = choice [try (fmap HiValueFunction pHiFun), try pHiValueBool, try pHiValueNull, try pHiValueNumber, try pHiValueString]

pHiValueExpr :: Parser HiExpr
pHiValueExpr = fmap HiExprValue pHiValue

pApply :: Parser HiExpr
pApply = do
  _ <- pSpace
  f <- choice [try pHiValueExpr, pListExpr]
  more f

more :: HiExpr -> Parser HiExpr
more expr = do
  _ <- pSpace
  args <- optional $ try (between (symbol "(") (symbol ")") (pExpr `sepBy` symbol ","))
  case args of
    Just exprs -> more (HiExprApply expr exprs)
    Nothing -> return expr

pBracketedExpr :: Parser HiExpr
pBracketedExpr = between (symbol "(") (symbol ")") pExpr

pListExpr :: Parser HiExpr
pListExpr =
  fmap
    (HiExprApply (HiExprValue (HiValueFunction HiFunList)))
    (between (symbol "[") (symbol "]") (pExpr `sepBy` symbol ","))

pExpr :: Parser HiExpr
pExpr = makeExprParser (choice (fmap try [pApply, pBracketedExpr, pListExpr])) table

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