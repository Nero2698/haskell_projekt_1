module HaskLab.Query
  ( StreamKind (..)
  , StreamSource (..)
  , Predicate (..)
  , FilterExpr (..)
  , Aggregation (..)
  , Query (..)
  , QueryResult (..)
  , Command (..)
  , parseInteger
  , parseRpn
  , parseCommand
  , compileFilter
  , evalQuery
  ) where

import qualified Data.List as L
import Text.Read (readMaybe)
import HaskLab.Audit (Audit, Reportable (..), tellAudit)
import HaskLab.Engine (
    fibonacci, 
    hasPeriodGt,
    hasRecipGte,
    isPalindromeBase, 
    isPrime, 
    primes)

-- 1. Rekurencyjne ADT poleceń, zapytań i filtrów

data StreamKind = StreamPrimes | StreamFib | StreamNat
  deriving (Show, Eq)

data StreamSource
  = Take Int StreamKind
  | Upto Integer StreamKind
  deriving (Show, Eq)

data Predicate
  = PredPrime
  | PredPalindrome Integer
  | PredMod Integer Integer
  | PredPeriodGt Integer Integer
  | PredRecipGte Integer
  deriving (Show, Eq)

data FilterExpr
  = AlwaysTrue
  | Pred Predicate
  | Not FilterExpr
  | And FilterExpr FilterExpr
  | Or FilterExpr FilterExpr
  deriving (Show, Eq)

data Aggregation = AggList | AggCount | AggSum | AggMax
  deriving (Show, Eq)

data Query = Query
  { qAgg    :: Aggregation
  , qSource :: StreamSource
  , qFilter :: FilterExpr
  } deriving (Show, Eq)

data QueryResult
  = ResList [Integer]
  | ResCount Integer
  | ResSum Integer
  | ResMax (Maybe Integer)
  deriving (Show, Eq)

instance Reportable QueryResult where
  toReport (ResList xs)       = show xs
  toReport (ResCount c)       = "count = " ++ show c
  toReport (ResSum s)         = "sum = " ++ show s
  toReport (ResMax Nothing)   = "max = (brak elementow)"
  toReport (ResMax (Just m))  = "max = " ++ show m

data Command
  = CmdQuery Query
  | CmdAnalyze Integer
  | CmdMaxPeriod Integer Integer
  | CmdTrace Bool
  | CmdHelp
  | CmdQuit
  deriving (Show, Eq)


-- 2. Bezpieczny parser liczb i stosowy parser ONP (Either String)


--Bezpieczne parsowanie Integer .
parseInteger :: String -> Either String Integer
parseInteger s =
  case readMaybe s of
    Just n  -> Right n
    Nothing -> Left ("Niepoprawna liczba calkowita: " ++ s)

parseAggregation :: String -> Either String Aggregation
parseAggregation "list"  = Right AggList
parseAggregation "count" = Right AggCount
parseAggregation "sum"   = Right AggSum
parseAggregation "max"   = Right AggMax
parseAggregation s       = Left ("Nieznana agregacja: " ++ s)

parseStreamKind :: String -> Either String StreamKind
parseStreamKind "primes" = Right StreamPrimes
parseStreamKind "fib"    = Right StreamFib
parseStreamKind "nat"    = Right StreamNat
parseStreamKind s        = Left ("Nieznany strumien: " ++ s)

-- Stosowy parser wyrażeń w Odwrotnej Notacji Polskiej.
parseRpn :: [String] -> [FilterExpr] -> Either String FilterExpr
parseRpn [] []    = Right AlwaysTrue
parseRpn [] [e]   = Right e
parseRpn [] stack =
  Left ("Niepoprawne wyrazenie ONP: na stosie zostalo " ++ show (length stack) ++ " elementow.")
parseRpn ("NOT" : ts) (e : stack) =
  parseRpn ts (Not e : stack)
parseRpn ("NOT" : _) [] =
  Left "Operator NOT wymaga 1 argumentu na stosie."
parseRpn ("AND" : ts) (e2 : e1 : stack) =
  parseRpn ts (And e1 e2 : stack)
parseRpn ("AND" : _) _ =
  Left "Operator AND wymaga 2 argumentow na stosie."
parseRpn ("OR" : ts) (e2 : e1 : stack) =
  parseRpn ts (Or e1 e2 : stack)
parseRpn ("OR" : _) _ =
  Left "Operator OR wymaga 2 argumentow na stosie."
parseRpn ("prime" : ts) stack =
  parseRpn ts (Pred PredPrime : stack)
parseRpn ("palindrome" : bStr : ts) stack = do
  b <- parseInteger bStr
  if b < 2
    then Left "Podstawa w predykacie palindrome musi byc >= 2."
    else parseRpn ts (Pred (PredPalindrome b) : stack)
parseRpn ["palindrome"] _ =
  Left "Predykat palindrome wymaga argumentu <b>."
parseRpn ("mod" : mStr : rStr : ts) stack = do
  m <- parseInteger mStr
  r <- parseInteger rStr
  if m <= 0
    then Left "Dzielnik m w predykacie mod musi byc > 0."
    else parseRpn ts (Pred (PredMod m r) : stack)
parseRpn ("mod" : _) _ =
  Left "Predykat mod wymaga 2 argumentow: <m> <r>."
parseRpn ("period>" : bStr : kStr : ts) stack = do
  b <- parseInteger bStr
  k <- parseInteger kStr
  if b < 2
    then Left "Podstawa b w predykacie period> musi byc >= 2."
    else parseRpn ts (Pred (PredPeriodGt b k) : stack)
parseRpn ("period>" : _) _ =
  Left "Predykat period> wymaga 2 argumentow: <b> <k>."
parseRpn ("recip>=" : kStr : ts) stack = do
  k <- parseInteger kStr
  parseRpn ts (Pred (PredRecipGte k) : stack)
parseRpn ["recip>="] _ =
  Left "Predykat recip>= wymaga argumentu <k>."
parseRpn (tok : _) _ =
  Left ("Nieznany token w filtrze ONP: " ++ tok)

-- Parser całej linii polecenia z REPL.
parseCommand :: String -> Either String Command
parseCommand input =
  case words input of
    [] -> Left "Puste polecenie."
    [":quit"] -> Right CmdQuit
    [":q"] -> Right CmdQuit
    [":help"] -> Right CmdHelp
    [":trace", "on"] -> Right (CmdTrace True)
    [":trace", "off"] -> Right (CmdTrace False)
    (":trace" : _) -> Left "Uzycie: :trace on | :trace off"
    ["analyze", n] -> CmdAnalyze <$> parseInteger n
    ("analyze" : _) -> Left "Uzycie: analyze <liczba>"
    ["maxperiod", bStr, nStr] -> do
      b <- parseInteger bStr
      n <- parseInteger nStr
      if b < 2
        then Left "Podstawa b w maxperiod musi byc >= 2."
        else if n < 1
          then Left "Limit n w maxperiod musi byc >= 1."
          else Right (CmdMaxPeriod b n)
    ("maxperiod" : _) -> Left "Uzycie: maxperiod <b> <n>"
    (aggStr : modeStr : numStr : streamStr : rpnTokens) -> do
      agg    <- parseAggregation aggStr
      num    <- parseInteger numStr
      stream <- parseStreamKind streamStr
      src    <- case modeStr of
                  "take" ->
                    if num < 0
                      then Left "Liczba elementow dla take nie moze byc ujemna."
                      else Right (Take (fromIntegral num) stream)
                  "upto" -> Right (Upto num stream)
                  _      -> Left ("Nieznany tryb strumienia (oczekiwano take lub upto): " ++ modeStr)
      flt    <- parseRpn rpnTokens []
      Right (CmdQuery (Query agg src flt))
    _ -> Left "Niepoprawna skladnia polecenia. Wpisz :help, aby zobaczyc pomoc."

-- 3. Kompilator drzewa AST do HOF (compileFilter)


compilePredicate :: Predicate -> (Integer -> Bool)
compilePredicate PredPrime          = isPrime
compilePredicate (PredPalindrome b) = isPalindromeBase b
compilePredicate (PredMod m r)      = (== r) . (`mod` m)
compilePredicate (PredPeriodGt b k) = hasPeriodGt b k
compilePredicate (PredRecipGte k)   = hasRecipGte k

-- Kompiluje drzewo filtrów jednokrotnie do funkcji wyższego rzędu.
compileFilter :: FilterExpr -> (Integer -> Bool)
compileFilter AlwaysTrue  = const True
compileFilter (Pred p)    = compilePredicate p
compileFilter (Not e)     = not . compileFilter e
compileFilter (And e1 e2) =
  let f1 = compileFilter e1
      f2 = compileFilter e2
  in \x -> f1 x && f2 x
compileFilter (Or e1 e2)  =
  let f1 = compileFilter e1
      f2 = compileFilter e2
  in \x -> f1 x || f2 x


-- 4. Leniwy ewaluator zapytań (evalQuery)

streamValues :: StreamKind -> [Integer]
streamValues StreamPrimes = primes
streamValues StreamFib    = fibonacci
streamValues StreamNat    = [1 ..]

--Ewaluacja zapytania z logowaniem w monadzie Audit i ścisłym zwijaniem.
evalQuery :: Query -> Audit QueryResult
evalQuery (Query agg src flt) = do
  tellAudit ("Kompilacja filtra: " ++ show flt)
  let predFn = compileFilter flt
  tellAudit ("Zrodlo strumienia: " ++ show src)
  let filtered = case src of
        Take k kind   -> take k (filter predFn (streamValues kind))
        Upto lim kind -> filter predFn (takeWhile (<= lim) (streamValues kind))
  tellAudit ("Agregacja: " ++ show agg)
  let result = case agg of
        AggList  -> ResList filtered
        AggCount -> ResCount (L.foldl' (\acc _ -> acc + 1) 0 filtered)
        AggSum   -> ResSum (L.foldl' (+) 0 filtered)
        AggMax   -> ResMax (L.foldl' stepMax Nothing filtered)
  return result
  where
    stepMax Nothing x  = Just x
    stepMax (Just m) x = Just (max m x)