module HaskLab.Engine
  ( NumberClass (..)
  , NumberProfile (..)
  , divisors
  , properDivisors
  , aliquotSum
  , classifyNumber
  , primes
  , isPrime
  , primeFactors
  , toDigitsBase
  , isPalindromeBase
  , fibonacci
  , analyzeNumber
  , periodLength
  , hasPeriodGt
  , recipSolutions
  , hasRecipGte
  , MaxPeriodResult (..)
  , findMaxPeriod
  ) where

import qualified Data.List as L
import HaskLab.Audit (Audit, Reportable (..), tellAudit)

-- 1. Dzielniki i klasyfikacja liczb

data NumberClass = Deficient | Perfect | Abundant
  deriving (Show, Eq)

-- Wszystkie dodatnie dzielniki liczby n, posortowane rosnąco.
divisors :: Integer -> [Integer]
divisors n
  | n <= 0    = []
  | otherwise = low ++ reverse high
  where
    small = [d | d <- takeWhile (\d -> d * d <= n) [1 ..], n `mod` d == 0]
    low   = small
    high  = [n `div` d | d <- small, d * d /= n]

-- Dzielniki właściwe (dodatnie i ostro mniejsze od n).
properDivisors :: Integer -> [Integer]
properDivisors n = filter (< n) (divisors n)

-- Suma dzielników właściwych s(n).
--L.foldl zamiast sum zeby liczyn na bierzaco w stalej pamieci
aliquotSum :: Integer -> Integer
aliquotSum n = L.foldl' (+) 0 (properDivisors n)

-- Klasyfikacja liczby na podstawie s(n).
classifyNumber :: Integer -> NumberClass
classifyNumber n =
  case compare (aliquotSum n) n of
    LT -> Deficient
    EQ -> Perfect
    GT -> Abundant

-- 2. Strumienie leniwe, liczby pierwsze i systemy pozycyjne

-- Nieskończony strumień liczb pierwszych.
primes :: [Integer]
primes = 2 : filter isPrime [3, 5 ..]

-- Test pierwszości oparty o strumień primes (do pierwiastka z n).
isPrime :: Integer -> Bool
isPrime n
  | n < 2     = False
  | otherwise = all (\p -> n `mod` p /= 0) (takeWhile (\p -> p * p <= n) primes)

-- Rozkład na czynniki pierwsze jako lista par (czynnik, wykładnik).
primeFactors :: Integer -> [(Integer, Integer)]
primeFactors n
  | n < 2     = []
  | otherwise = go n primes
  where
    go 1 _ = []
    go _ [] = []
    go m (p : ps)
      | p * p > m      = [(m, 1)]
      | m `mod` p == 0 =
          let (k, rest) = countDiv m p 0
          in (p, k) : go rest ps
      | otherwise      = go m ps

    countDiv m p acc
      | m `mod` p == 0 = countDiv (m `div` p) p (acc + 1)
      | otherwise      = (acc, m)

-- Rozbicie liczby na listę cyfr w systemie o podstawie b.
toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase b n
  | b < 2     = []
  | n == 0    = [0]
  | otherwise = go (abs n) []
  where
    go 0 acc = acc
    go m acc = go (m `div` b) ((m `mod` b) : acc)

-- Sprawdzenie, czy zapis liczby n w podstawie b jest palindromem.
isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase b n
  | b < 2 || n < 0 = False
  | otherwise      =
      let ds = toDigitsBase b n
      in ds == reverse ds

-- Nieskończony strumień liczb Fibonacciego.
fibonacci :: [Integer]
fibonacci = 0 : 1 : zipWith (+) fibonacci (drop 1 fibonacci)


-- 3. Profilowanie liczby (NumberProfile + Audit + Reportable)

data NumberProfile = NumberProfile
  { npValue   :: Integer
  , npClass   :: NumberClass
  , npFactors :: [(Integer, Integer)]
  , npPalDec  :: Bool
  , npPalBin  :: Bool
  } deriving (Show, Eq)

instance Reportable NumberProfile where
  toReport p = unlines
    [ "=== Profil liczby " ++ show (npValue p) ++ " ==="
    , "Klasyfikacja:      " ++ show (npClass p)
    , "Rozklad pierwszy:  " ++ formatFactors (npFactors p)
    , "Palindrom (dec):   " ++ show (npPalDec p)
    , "Palindrom (bin):   " ++ show (npPalBin p)
    ]
    where
      formatFactors [] = "(brak)"
      formatFactors fs = L.intercalate " * " (map fmt fs)
      fmt (base, 1)    = show base
      fmt (base, e)    = show base ++ "^" ++ show e

--Pełna analiza liczby z zapisem kroków w monadzie Audit.
analyzeNumber :: Integer -> Audit NumberProfile
analyzeNumber n = do
  tellAudit ("Start analizy liczby: " ++ show n)
  let cls = classifyNumber n
  tellAudit ("Klasyfikacja (s(n)=" ++ show (aliquotSum n) ++ "): " ++ show cls)
  let facs = primeFactors n
  tellAudit ("Rozklad na czynniki pierwsze: " ++ show facs)
  let pal10 = isPalindromeBase 10 n
      pal2  = isPalindromeBase 2 n
  tellAudit ("Palindrom base 10: " ++ show pal10 ++ ", base 2: " ++ show pal2)
  return NumberProfile
    { npValue   = n
    , npClass   = cls
    , npFactors = facs
    , npPalDec  = pal10
    , npPalBin  = pal2
    }


-- 4. Wariant C: Ułamki okresowe i równanie egipskie

-- | Usuwa z liczby m wszystkie czynniki pierwsze wspólne z podstawą b.
stripBaseFactors :: Integer -> Integer -> Integer
stripBaseFactors b m =
  let g = gcd b m
  in if g == 1 then m else stripBaseFactors b (m `div` g)

--Długość okresu ułamka 1/n w bazie b (rząd multiplikatywny b mod m).
periodLength :: Integer -> Integer -> Integer
periodLength b n
  | b < 2 || n <= 1 = 0
  | otherwise       =
      let m = stripBaseFactors b n
      in if m == 1
           then 0
           else findOrder m (b `mod` m) 1
  where
    findOrder m remVal step
      | remVal == 1 = step
      | otherwise   = findOrder m ((remVal * b) `mod` m) (step + 1)

-- Predykat: okres 1/n w bazie b jest ostro większy od k.
hasPeriodGt :: Integer -> Integer -> Integer -> Bool
hasPeriodGt b k n = periodLength b n > k

-- Liczba rozwiązań równania 1/a + 1/b = 1/n (dla 0 < a <= b).
recipSolutions :: Integer -> Integer
recipSolutions n
  | n <= 0    = 0
  | otherwise =
      let divsOfSquare = L.foldl' (\acc (_, e) -> acc * (2 * e + 1)) 1 (primeFactors n)
      in (divsOfSquare + 1) `div` 2

--Predykat: równanie 1/a + 1/b = 1/n ma >= k rozwiązań.
hasRecipGte :: Integer -> Integer -> Bool
hasRecipGte k n = recipSolutions n >= k

-- Typ wynikowy komendy maxperiod <b> <n>.
data MaxPeriodResult = MaxPeriodResult
  { mpBase         :: Integer
  , mpLimit        :: Integer
  , mpMaxPeriod    :: Integer
  , mpDenominators :: [Integer]
  } deriving (Show, Eq)

instance Reportable MaxPeriodResult where
  toReport r = unlines
    [ "=== Najdluzszy okres 1/d (baza " ++ show (mpBase r) ++ ", d <= " ++ show (mpLimit r) ++ ") ==="
    , "Maksymalna dlugosc okresu: " ++ show (mpMaxPeriod r)
    , "Mianowniki:                " ++ show (mpDenominators r)
    ]

-- Znajduje wszystkie mianowniki d <= n o najdłuższym okresie 1/d w bazie b.
findMaxPeriod :: Integer -> Integer -> Audit MaxPeriodResult
findMaxPeriod b n = do
  tellAudit ("Szukam najdluzszego okresu w bazie " ++ show b ++ " dla d <= " ++ show n)
  let pairs = [(d, periodLength b d) | d <- [1 .. n]]
      (bestP, bestDsRev) = L.foldl' step (0, []) pairs
      bestDs = reverse bestDsRev
  tellAudit ("Znaleziona maksymalna dlugosc okresu: " ++ show bestP)
  tellAudit ("Liczba mianownikow z tym okresem: " ++ show (length bestDs))
  return MaxPeriodResult
    { mpBase         = b
    , mpLimit        = n
    , mpMaxPeriod    = bestP
    , mpDenominators = bestDs
    }
  where
    step (curMax, ds) (d, p)
      | p > curMax  = (p, [d])
      | p == curMax = (curMax, d : ds)
      | otherwise   = (curMax, ds)