{-# LANGUAGE FlexibleContexts #-}
module Data.Formula (
      Formula
    , Data.Formula.parse
    , parseStrict
    , parse'
    , evalFormula
    , formulaVars
    , formulaConst
    , formulaHasDice
    , formulaBounds
) where

import PreludeL
import Prelude hiding (read)
import Data.List (nub)
import System.Random
import Text.ParserCombinators.Parsec hiding (token)
import Text.Parsec.Expr
import qualified Data.Map as Map
import Control.Applicative ((<*>), (<*), (*>))
import qualified Control.Monad.State as State
import Control.Monad.Except
import Text.Read (Read(readsPrec))

main = do
    print $ Data.Formula.parse "(5+2)*2+3d2"
    print $ Data.Formula.parse "(1-7+50)*100/70"
    print $ Data.Formula.parse "min(1,3)"
    print $ Data.Formula.parse "max(agi*6, 95)"
    print $ Data.Formula.parse "(lv)d(8 + max(vit-15, min(-(vit=5) + 5-vit,0)))"
    print $ Data.Formula.parse "(lv)d6 + lv*max(vit-15,min(-(vit=5)+vit-5,0)))"
    let f = read "lv*max(vit-15,min(-(vit=5)+vit-5,0)))"

    let gen = mkStdGen 0 
    let m = Map.insert "lv" 1 . Map.insert "vit" 8 $ Map.empty 
    print $ evalFormula m f gen

    let f = read "min(agi*6, 95)" :: Formula
    print f
    let fs = read "[min(agi*6, 95),(5+2)*2+3d2]" :: [Formula]
    print fs

parse :: String -> Either ParseError Formula
parse = Text.ParserCombinators.Parsec.parse cmpr ""

-- | Strict formula parser that rejects trailing unparsed input.
parseStrict :: String -> Either ParseError Formula
parseStrict = Text.ParserCombinators.Parsec.parse (cmpr <* token eof) ""

parse' :: String -> Formula
parse' s = case Data.Formula.parse s of Right f -> f
                                        Left msg -> error $ show msg

-- | Extract deduplicated variable names referenced in a Formula.
formulaVars :: Formula -> [String]
formulaVars = nub . go
  where
    go (Value _)       = []
    go (Variable v)    = [v]
    go (Operate _ a b) = go a ++ go b
    go (Dice a b)      = go a ++ go b
    go (MinOf a b)     = go a ++ go b
    go (MaxOf a b)     = go a ++ go b

-- | Return Just n when a Formula is a literal integer constant.
formulaConst :: Formula -> Maybe Int
formulaConst (Value n) = Just n
formulaConst _         = Nothing

-- | Whether a Formula contains any Dice node (randomness).
formulaHasDice :: Formula -> Bool
formulaHasDice (Value _)       = False
formulaHasDice (Variable _)    = False
formulaHasDice (Dice _ _)      = True
formulaHasDice (Operate _ a b) = formulaHasDice a || formulaHasDice b
formulaHasDice (MinOf a b)     = formulaHasDice a || formulaHasDice b
formulaHasDice (MaxOf a b)     = formulaHasDice a || formulaHasDice b

-- | Compute exact theoretical (min, max) bounds for a Formula given concrete variable bindings.
--
-- >>> formulaBounds Map.empty (parse' "min(60,((((4+(1)d(5))+(max(0,((1)d(10)-9))*10))+(max(0,((1)d(100)-99))*20))+(max(0,((1)d(1000)-999))*30)))")
-- Right (5,60)
-- >>> formulaBounds (Map.fromList [("lv", 5), ("vit", 18)]) (parse' "(lv)d10 + lv*max(vit-15,min(-(vit=5)+vit-5,0))")
-- Right (20,65)
formulaBounds :: Map.Map String Int -> Formula -> Either String (Int, Int)
formulaBounds m = go
  where
    go (Value n)    = Right (n, n)
    go (Variable v) = case Map.lookup v m of
      Nothing -> Left ("not defined value of " ++ v)
      Just x  -> Right (x, x)
    go (MinOf a b) = do
      (a1, a2) <- go a
      (b1, b2) <- go b
      Right (min a1 b1, min a2 b2)
    go (MaxOf a b) = do
      (a1, a2) <- go a
      (b1, b2) <- go b
      Right (max a1 b1, max a2 b2)
    go (Dice n1 n2) = do
      (c1, c2) <- go n1
      (s1, s2) <- go n2
      if c1 < 0 then
        Left ("invalid dice count: " ++ show c1)
      else if s1 <= 0 then
        Left ("invalid dice faces: " ++ show s1)
      else
        Right (c1, c2 * s2)
    go (Operate op a b) = do
      (a1, a2) <- go a
      (b1, b2) <- go b
      case op of
        Addition    -> Right (a1 + b1, a2 + b2)
        Subtraction -> Right (a1 - b2, a2 - b1)
        Production  ->
          let ps = [a1 * b1, a1 * b2, a2 * b1, a2 * b2]
          in Right (minimum ps, maximum ps)
        Division    ->
          if b1 <= 0 && b2 >= 0 then
            Left "division by zero"
          else do
            let safeDiv x y =
                  if x == minBound && y == (-1)
                    then Left "division overflow"
                    else Right (x `div` y)
            q1 <- safeDiv a1 b1
            q2 <- safeDiv a1 b2
            q3 <- safeDiv a2 b1
            q4 <- safeDiv a2 b2
            let qs = [q1, q2, q3, q4]
            Right (minimum qs, maximum qs)
        Surplus     ->
          if b1 <= 0 && b2 >= 0 then
            Left "modulo by zero"
          else if b1 == b2 && b1 > 0 then
            if a1 == a2 then
              let r = a1 `mod` b1 in Right (r, r)
            else if a2 - a1 >= b1 then
              Right (0, b1 - 1)
            else
              let r1 = a1 `mod` b1
                  r2 = a2 `mod` b1
              in if r1 <= r2 then Right (r1, r2) else Right (0, b1 - 1)
          else if b1 > 0 then
            Right (0, b2 - 1)
          else
            Right (b1 + 1, 0)
        Equal          ->
          if a1 == a2 && b1 == b2 then let r = boolToInt (a1 == b1) in Right (r, r)
          else if a2 < b1 || b2 < a1 then Right (0, 0)
          else Right (0, 1)
        LesserThan     ->
          if a2 < b1 then Right (1, 1)
          else if a1 >= b2 then Right (0, 0)
          else Right (0, 1)
        LesserOrEqual  ->
          if a2 <= b1 then Right (1, 1)
          else if a1 > b2 then Right (0, 0)
          else Right (0, 1)
        GreaterThan    ->
          if a1 > b2 then Right (1, 1)
          else if a2 <= b1 then Right (0, 0)
          else Right (0, 1)
        GreaterOrEqual ->
          if a1 >= b2 then Right (1, 1)
          else if a2 < b1 then Right (0, 0)
          else Right (0, 1)

-- ================================================================================
--
{- 
 - cmpr    ::= expr = cmpr | expr < cmpr | expr <= cmpr | expr > cmpr | expr >= cpmr | expr
 - expr    ::= term + expr | term - expr | term
 - term    ::= factor * term | factor / term | factor
 - factor  ::= (expr) | value
 - value   ::= integer | dice | var
 - integer ::= ... -2 | -1 | 0 | 1 | 2 ...
 - dice    ::= natural 'd' natural
 - natural ::= 0 | 1 | 2 ...
 -}

-- | type of operator.
data OperatorKind = Equal
                  | LesserThan
                  | LesserOrEqual
                  | GreaterThan
                  | GreaterOrEqual
                  | Addition
                  | Subtraction
                  | Production
                  | Division
                  | Surplus
  deriving Eq

instance Show OperatorKind where
    show Equal          = "="
    show LesserThan     = "<"
    show LesserOrEqual  = "<="
    show GreaterThan    = ">"
    show GreaterOrEqual = ">="
    show Addition       = "+"
    show Subtraction    = "-"
    show Production     = "*"
    show Division       = "/"
    show Surplus        = "%"

-- | formula expression.
data Formula = Value Int
             | Operate OperatorKind Formula Formula
             | Variable String
             | Dice Formula Formula
             | MinOf Formula Formula
             | MaxOf Formula Formula
  deriving Eq

-- $
-- >>> let f1 = parse' "1d10+lv/2"
-- >>> read (show f1) == f1
-- True
--
-- >>> let f2 = parse' "min(60, 4+1d5+max(0,1d10-9)*10+max(0,1d100-99)*20+max(0,1d1000-999)*30)"
-- >>> read (show f2) == f2
-- True
--
-- >>> let f2' = parse' "min(60,((((4+1d5)+(max(0,(1d10-9))*10))+(max(0,(1d100-99))*20))+(max(0,(1d1000-999))*30)))"
-- >>> read (show f2') == f2'
-- True
--
-- >>> let f2'' = parse' "(lv)d10 + lv*max(vit-15,min(-(vit=5)+vit-5,0)))"
-- >>> read (show f2'') == f2''
-- True
--
-- >>> let f3 = parse' "1d10+lv/2"
-- >>> let f4 = parse' "min(60, 4+1d5+max(0,1d10-9)*10+max(0,1d100-99)*20+max(0,1d1000-999)*30)"
-- >>> read (show [f3, f4]) == [f3, f4]
-- True
--
-- >>> let f5 = parse' "min(95,max(50+5*lv-10*o.lv-20,5))"
-- >>> read (show f5) == f5
-- True
--
-- >>> let f6 = parse' "lv>=4"
-- >>> read (show f6) == f6
-- True
--
-- >>> let f7 = parse' "(evf.40<2)*100"
-- >>> read (show f7) == f7
-- True
--
-- >>> let f8 = parse' "(lv>5)*100"
-- >>> read (show f8) == f8
-- True
instance Show Formula where
    show (Value n)       = show n
    show (Operate o n m) = "(" ++ show n ++ show o ++ show m ++ ")"
    show (Variable v)    = v
    show (Dice n m)      = "(" ++ show n ++ ")d(" ++ show m ++ ")"
    show (MinOf n m)     = "min(" ++ show n ++ "," ++ show m ++ ")"
    show (MaxOf n m)     = "max(" ++ show n ++ "," ++ show m ++ ")"

instance Read Formula where
    readsPrec n t = let t' = takeNextComma t 0;
                        f' = Data.Formula.parse t'
                    in case f' of Right f -> [(f, drop (length t') t)]
                                  _       -> []
      where
        takeNextComma (',':_)  0 = []
        takeNextComma (')':_)  0 = []
        takeNextComma (']':_)  _ = []
        takeNextComma ('}':_)  _ = []
        takeNextComma ('(':cs) n = '(' : takeNextComma cs (n + 1)
        takeNextComma (')':cs) n = ')' : takeNextComma cs (n - 1)
        takeNextComma (c:cs)   n =  c  : takeNextComma cs n
        takeNextComma []       _ = []

cmpr = buildExpressionParser table (token factor) <?> "expression"
  where
    table = [
             [binary "*" (Operate Production ) AssocLeft, binary "/"  (Operate Division      ) AssocLeft, binary "%" (Operate Surplus   ) AssocLeft]
            ,[binary "+" (Operate Addition   ) AssocLeft, binary "-"  (Operate Subtraction   ) AssocLeft]
            ,[binary "=" (Operate Equal      ) AssocLeft
             ,binary "<=" (Operate LesserOrEqual ) AssocLeft
             ,binary "<" (Operate LesserThan ) AssocLeft
             ,binary ">=" (Operate GreaterOrEqual) AssocLeft
             ,binary ">" (Operate GreaterThan) AssocLeft
             ]
            ]
    binary mark fun = Infix (try (string mark) >> return fun)
   
factor :: GenParser Char st Formula
factor =  try dice
      <|> try (char '(' *> token cmpr <* char ')')
      <|> try (Value <$> integer)
      <|> try minOf
      <|> try maxOf
      <|> (char '-' >> (Operate Production (Value (-1)) <$> factor))
      <|> (char '+' >> factor)
      <|> variable

token :: GenParser Char st a -> GenParser Char st a
token p = many (char ' ') *> p <* many (char ' ')

natural :: GenParser Char st Int
natural = read <$> many1 digit

integer :: GenParser Char st Int
integer = (char '-' >> (*(-1)) <$> natural) <|> (char '+' >> natural) <|> natural

variable :: GenParser Char st Formula
variable = Variable <$> many1 (noneOf " +-*/%=<>(),")

dice :: GenParser Char st Formula
dice =  Dice <$> (try (Value <$> natural) <|> (char '(' *> token cmpr <* char ')'))
             <*> (char 'd' >> 
                 (try (Value <$> natural) <|> (char '(' *> token cmpr <* char ')')))

minOf :: GenParser Char st Formula
minOf = MinOf <$> (token (string "min(") *> token cmpr) <*> (char ',' *> token cmpr) <* token (char ')')

maxOf :: GenParser Char st Formula
maxOf = MaxOf <$> (token (string "max(") *> token cmpr) <*> (char ',' *> token cmpr) <* token (char ')')

-- ================================================================================

evalFormula :: Map.Map String Int -> Formula -> StdGen -> (Either String Int, StdGen)
evalFormula m f = State.runState (runExceptT $ eval' m f)

eval' :: Map.Map String Int -> Formula -> ExceptT String (State.State StdGen) Int
eval' _ (Value n) = return n
eval' m (Operate Equal          n1 n2) = fmap boolToInt $ (==) <$> eval' m n1 <*> eval' m n2
eval' m (Operate LesserThan     n1 n2) = fmap boolToInt $ (< ) <$> eval' m n1 <*> eval' m n2
eval' m (Operate LesserOrEqual  n1 n2) = fmap boolToInt $ (<=) <$> eval' m n1 <*> eval' m n2
eval' m (Operate GreaterThan    n1 n2) = fmap boolToInt $ (> ) <$> eval' m n1 <*> eval' m n2
eval' m (Operate GreaterOrEqual n1 n2) = fmap boolToInt $ (>=) <$> eval' m n1 <*> eval' m n2
eval' m (Operate Addition       n1 n2) = (+) <$> eval' m n1 <*> eval' m n2
eval' m (Operate Subtraction    n1 n2) = (-) <$> eval' m n1 <*> eval' m n2
eval' m (Operate Production     n1 n2) = (*) <$> eval' m n1 <*> eval' m n2
eval' m (Operate Division       n1 n2) = do
    v1 <- eval' m n1
    v2 <- eval' m n2
    if v2 == 0 then
        throwError "division by zero"
    else if v1 == minBound && v2 == (-1) then
        throwError "division overflow"
    else
        return (v1 `div` v2)
eval' m (Operate Surplus        n1 n2) = do
    v1 <- eval' m n1
    v2 <- eval' m n2
    if v2 == 0 then
        throwError "modulo by zero"
    else if v1 == minBound && v2 == (-1) then
        return 0
    else
        return (v1 `mod` v2)
eval' m (Variable name) = case Map.lookup name m of Nothing -> throwError $ "not defined value of " ++ name
                                                    Just v  -> return v
eval' m (Dice n1 n2) = do
    n1' <- eval' m n1
    n2' <- eval' m n2
    if n1' < 0 then
        throwError $ "invalid dice count: " ++ show n1'
    else if n2' <= 0 then
        throwError $ "invalid dice faces: " ++ show n2'
    else if n1' == 0 then
        return 0
    else if n2' == 1 then
        return n1'
    else
        rollDice n1' n2' 0
  where
    rollDice 0 _ acc = return acc
    rollDice k s acc = do
        (v, g') <- State.gets (randomR (1, s))
        State.put g'
        let acc' = acc + v
        acc' `seq` rollDice (k - 1) s acc'

eval' m (MinOf n1 n2) = min <$> eval' m n1 <*> eval' m n2
eval' m (MaxOf n1 n2) = max <$> eval' m n1 <*> eval' m n2

boolToInt b = if b then 1 else 0
