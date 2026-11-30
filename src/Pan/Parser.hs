module Pan.Parser
  ( runParser
  , parse
  , parseExpr
  , parseLam
  , parseOp
  , parseApp
  , parseAtom
  ) where

import Control.Applicative
import Control.Monad.RWS

import Pan.Token
  ( Token
  )
import qualified Pan.Token as T

import Pan.Expr
  ( Op
  , Expr
  )
import qualified Pan.Expr as E

parse :: [Token] -> Expr
parse ts =
  case runParser parseExpr ts of
    Just (expr, []) -> expr
    Just (_, msgs) -> error $ unlines msgs
    Nothing -> error "Parse error"

type Parser = RWST () [String] [Token] Maybe

runParser :: Parser a -> [Token] -> Maybe (a, [String])
runParser p ts = evalRWST p () ts

peek :: Parser Token
peek = do
  ts <- get
  case ts of
    [] -> return T.EOF
    (t : _) -> return t

next :: Parser Token
next = do
  ts <- get
  case ts of
    [] -> return T.EOF
    (t : ts') -> do
      put ts'
      return t

warn :: String -> Parser ()
warn = tell . pure

try :: Parser a -> Parser (Maybe a)
try p = (p >>= return . Just) <|> return Nothing

parseKeyword :: T.Keyword -> Parser ()
parseKeyword k = do
  (T.Keyword k') <- next
  if k == k' then return () else fail "bad keyword"

parseSymbol :: T.Symbol -> Parser ()
parseSymbol s = do
  (T.Symbol s') <- next
  if s == s' then return () else fail "bad symbol"

parseExpr :: Parser Expr
parseExpr = parseLet <|> parseLam <|> parseOp

parseLet :: Parser Expr
parseLet = do
  parseKeyword T.Let
  (E.Var lhs) <- parseVar
  parseSymbol T.Eq
  rhs <- parseExpr
  parseKeyword T.In
  body <- parseExpr
  return (E.Let lhs rhs body)

parseLam :: Parser Expr
parseLam = do
  parseSymbol T.Backslash
  (E.Var param) <- parseVar
  parseSymbol T.Dot
  body <- parseExpr
  return (E.Lam param body)

parseOp :: Parser Expr
parseOp = parseOp' 0
  where
    parseOp' :: Int -> Parser Expr
    parseOp' mp = parseInfix mp

    precPrefix :: Op -> Int
    precPrefix E.Add = 5
    precPrefix E.Sub = 5
    precPrefix _ = -67

    parsePrefixOp :: Parser Op
    parsePrefixOp = do
      t <- next
      case t of
        T.Symbol T.Plus -> return E.Add
        T.Symbol T.Minus -> return E.Sub
        _ -> fail "bad op"

    parsePrefix :: Parser Expr
    parsePrefix = do
      op <- parsePrefixOp
      let p = precPrefix op
      e <- parseOp' p
      return (E.UnOp op e)

    -- The next operator is part of the current expression iff. its left
    -- precedence is at least that of the right precedence of the
    -- previous operator.

    -- In a string like 1 + 2 * 3, where (1 +) is the current expression and
    -- operator, we need to decide whether '2' belongs to this expression or the
    -- next. If the operator following '2' has a higher precedence, then we know
    -- that '2' belongs to the next expression. This precedence-checking happens
    -- in parseInfixOp, which parses an infix operator that is (validly) part of
    -- the current expression (invalid when the clause above does not hold).

    precInfix :: Op -> (Int, Int)
    precInfix E.Add = (1, 2)
    precInfix E.Sub = (1, 2)
    precInfix E.Mul = (3, 4)

    parseInfixOp :: Int -> Parser (Op, Int)
    parseInfixOp mp = do
      t <- next
      op <- case t of
        T.Symbol T.Plus -> pure E.Add
        T.Symbol T.Minus -> pure E.Sub
        T.Symbol T.Star -> pure E.Mul
        _ -> fail "bad op"
      let (lp, rp) = precInfix op
      if lp >= mp
        then return (op, rp)
        else fail "bad op"

    parseInfix :: Int -> Parser Expr
    parseInfix mp = do
      lhs <- parseOperand
      go lhs
        where
          go lhs = do
            l <- try (parseInfixOp mp)
            case l of
              Nothing -> return lhs
              Just (op, rp) -> do
                rhs <- parseOp' rp
                go (E.BinOp op lhs rhs)

    parseOperand :: Parser Expr
    parseOperand = parsePrefix <|> parseApp <|> parseAtom

parseApp :: Parser Expr
parseApp = do
  (f : args) <- some parseAtom
  return (foldl E.App f args)

parseAtom :: Parser Expr
parseAtom = parseVar <|> parseInt <|> parseParens

parseVar :: Parser Expr
parseVar = do
  T.Ident x <- next
  return (E.Var x)

parseInt :: Parser Expr
parseInt = do
  T.Int v <- next
  return (E.Int v)

parseParens :: Parser Expr
parseParens = do
  parseSymbol T.LP
  e <- parseExpr
  parseSymbol T.RP <|> warn "Missing ')'"
  return e
