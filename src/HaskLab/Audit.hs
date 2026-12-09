module HaskLab.Audit
  ( Audit (..)
  , tellAudit
  , runAudit
  , evalAudit
  , Reportable (..)
  ) where

-- potrzebne jest do zapisywania operowania Auditem. dzieki temu w audicie sa 2 'przegrodki'. w 1 zapisywanie sa logi abysmy mogli wypisywac
-- komunikaty w konsoli, a w 2 jest miejsce na jakis wynik czy zmienna (napis, liczbe etc.) (np Audit["dodajemy 2+2"] 4)
--delivering pozwala operowac nowo stworzonym typem. dzieki Show mozliwe jest wypisywanie w konsoli, a dzieki Eq (equal) mozna przyrownywac (==)
data Audit a = Audit [String] a
  deriving (Show, Eq)


-- w haskellu do dziala na na typach, ktore sa monada, a zeby cos bylo monada to musi miec Functor i Applicative
--Functor pozwala modyfikowac 'zmienna' bez zmiany logu. znaczy ze posiadajac 'pudelko' np. Audit["krok_1"] 5 i chcemy uzyc zwyklej funkcji np.(+10)
-- to funkcja fmap(+10) (Audit ["krok_1"] 5) modyfikuje tylko to 5 i zwraca Audit["krok_1"] 15
instance Functor Audit where
  fmap f (Audit logs x) = Audit logs (f x)


-- pure 5 doda 'pudelko' bez loga  z 5 w a (Audit [] 5)
-- <*> uzywa sie kiedy funkcja i liczba sa w osobnych pudelkach np. Audit ["log1"] (+10) <*> Audit ["log2"] 5 da Audit ["log1", "log2"] 15
instance Applicative Audit where
  pure x = Audit [] x
  Audit logs1 f <*> Audit logs2 x = Audit (logs1 ++ logs2) (f x)


--laczenie krokow. >>= laczy kroki. np dla dodajDziesiec 5 >>= pomnozPrzezDwa bedzie to wygladac tak: w Audit log1 x bedzie Audit ["dodalem 10"] 15.
--potem do f jest przekazywane nastepne polecenie (pomnozPrzezDwa) a do x wartosc x (czyli 15) i jest to wywolywane. zwraca to w Audit log2 y 
-- Audit ["pomnozylem przez 2"] 30 i >>= skleja to, przez co wynik koncowy to:
--Audit ["dodalem 10", "pomnozylem przez 2"] 30
instance Monad Audit where
  return = pure
  Audit logs1 x >>= f =
    let Audit logs2 y = f x
    in Audit (logs1 ++ logs2) y

-- | Dopisuje pojedynczy wpis do dziennika audytu bez a.
tellAudit :: String -> Audit ()
tellAudit msg = Audit [msg] ()

-- | Rozpakowuje wynik monady Audit do pary (wartość, logi).
runAudit :: Audit a -> (a, [String])
runAudit (Audit logs val) = (val, logs)

-- | Zwraca samą wartość obliczenia, odrzucając logi.
evalAudit :: Audit a -> a
evalAudit (Audit _ val) = val

-- | Klasa typów zapewniająca jednolite formatowanie wyników.
class Reportable a where
  toReport :: a -> String