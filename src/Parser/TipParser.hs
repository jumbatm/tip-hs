module Parser.TipParser where

import Control.Applicative
import Data.Functor.Identity
import Parser.CharParser (CharParserState (..), getPos)
import Parser.Internal
import Parser.TipLexer

newtype TipProgram = TipProgram [Located Function] deriving (Show)

data Function = Function String [String] [Located Statement]
  deriving (Show, Eq)

data Statement
  = VariableDeclaration [String]
  | Output (Located Expression)
  | If (Located Expression) (Located Statement) (Maybe (Located Statement))
  | Return (Maybe (Located Expression))
  | Assignment (Located Expression) (Located Expression)
  | Expression (Located Expression)
  | While (Located Expression) (Located Statement)
  | Block [Located Statement]
  | Error (Located Expression)
  deriving (Show, Eq)

data Located a = Located SourceLocation a deriving (Show, Eq)

data UnOp = Dereference | AddressOf | Negate deriving (Show, Eq)

data BinOp = Add | Subtract | Multiply | Divide | GreaterThan | Equal deriving (Show, Eq)

data Expression
  = Int Int
  | NullLiteral
  | InputLiteral
  | Id String
  | Binary BinOp (Located Expression) (Located Expression)
  | Unary UnOp (Located Expression)
  | Call (Located Expression) [Located Expression]
  | Alloc (Located Expression)
  | Record [(String, Located Expression)]
  | RecordAccess (Located Expression) (Located String)
  deriving (Show, Eq)

annotateLoc :: TipParser a -> TipParser (Located a)
annotateLoc p = Located <$> getPos <*> p

atLoc :: Located a -> b -> Located b
atLoc (Located loc _) = Located loc

tipProgramP :: TipParser TipProgram
tipProgramP = TipProgram <$> (ws *> some (annotateLoc functionP))

relOpP :: TipParser (Located BinOp)
relOpP = annotateLoc $ GreaterThan <$ symbol ">" <|> Equal <$ keyword "=="

termOpP :: TipParser (Located BinOp)
termOpP =
  annotateLoc $
    Add <$ symbol "+"
      <|> Subtract <$ symbol "-"

factorOpP :: TipParser (Located BinOp)
factorOpP =
  annotateLoc $
    Multiply <$ symbol "*"
      <|> Divide <$ symbol "/"

buildBinary :: Located BinOp -> Located Expression -> Located Expression -> Located Expression
buildBinary (Located loc op) lhs rhs = Located loc $ Binary op lhs rhs

expressionP :: TipParser (Located Expression)
expressionP = chainl1 simpleExprP (buildBinary <$> relOpP)

simpleExprP :: TipParser (Located Expression)
simpleExprP = chainl1 termP (buildBinary <$> termOpP)

unOpP :: TipParser UnOp
unOpP = Negate <$ char '-' <|> AddressOf <$ char '&'

termP :: TipParser (Located Expression)
termP = chainl1 factorP (buildBinary <$> factorOpP)

factorP :: TipParser (Located Expression)
factorP = fieldAccessP <|> (buildUnary <$> annotateLoc unOpP <*> factorP)
  where
    buildUnary :: Located UnOp -> Located Expression -> Located Expression
    buildUnary (Located loc op) expr = Located loc (Unary op expr)

fieldAccessP :: TipParser (Located Expression)
fieldAccessP = foldl' (\expr field -> atLoc expr (RecordAccess expr field)) <$> dereferenceP <*> many (char '.' *> annotateLoc identifier)

dereferenceP :: TipParser (Located Expression)
dereferenceP = annotateLoc (Unary <$> (Dereference <$ char '*') <*> dereferenceP) <|> atomP

callP :: TipParser (Located Expression)
callP = foldl' buildCall <$> calleeP <*> many (parens (expressionP `sepBy` char ','))
  where
    calleeP :: TipParser (Located Expression)
    calleeP = annotateLoc idP <|> parens expressionP

    buildCall :: Located Expression -> [Located Expression] -> Located Expression
    buildCall callee args = atLoc callee $ Call callee args

atomP :: TipParser (Located Expression)
atomP =
  annotateLoc (keyword "alloc" *> (Alloc <$> factorP))
    <|> annotateLoc (intP <|> recordP <|> (NullLiteral <$ try (keyword "null")) <|> (InputLiteral <$ try (keyword "input")))
    <|> callP

recordP :: TipParser Expression
recordP = braces $ Record <$> ((,) <$> identifier <*> (char ':' *> expressionP)) `sepBy` char ','

intP :: TipParser Expression
intP = Int <$> intLit

idP :: TipParser Expression
idP = Id <$> identifier

-- TODO: Left factor rules starting with an expression so we don't need to backtrack assignments.
statementP :: TipParser (Located Statement)
statementP = annotateLoc $ blockP <|> ifP <|> whileP <|> ((variableDeclarationP <|> outputP <|> errorP <|> returnP <|> try assignmentP <|> (Expression <$> expressionP)) <* semi)

assignmentP :: TipParser Statement
assignmentP = Assignment <$> expressionP <*> (symbol "=" *> expressionP)

variableDeclarationP :: TipParser Statement
variableDeclarationP = VariableDeclaration <$> (keyword "var" *> (identifier `sepBy` char ','))

outputP :: TipParser Statement
outputP = Output <$> (keyword "output" *> expressionP)

errorP :: Parser CharParserState Identity Statement
errorP = Error <$> (keyword "error" *> expressionP)

whileP :: TipParser Statement
whileP = While <$> (keyword "while" *> parens expressionP) <*> statementP

ifP :: TipParser Statement
ifP =
  If
    <$> (keyword "if" *> parens expressionP)
    <*> statementP
    <*> optional (keyword "else" *> statementP)

blockP :: TipParser Statement
blockP = Block <$> braces (many statementP)

returnP :: TipParser Statement
returnP = Return <$> (keyword "return" *> optional expressionP)

functionP :: TipParser Function
functionP =
  Function
    <$> identifier
    <*> parens (identifier `sepBy` comma)
    <*> braces (many statementP)

runParser :: TipParser a -> String -> Identity (ParseResult (a, CharParserState))
runParser p s = unParser p (CharParserState s (SourceLocation (1, 1)))

parseProgram :: String -> ParseResult TipProgram
parseProgram prog = fst <$> runIdentity (runParser tipProgramP prog)

parse :: String -> ParseResult TipProgram
parse = (fst <$>) . runIdentity . runParser tipProgramP
