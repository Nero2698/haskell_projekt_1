module Main where

import System.IO (hFlush, isEOF, stdout)
import HaskLab.Audit (Audit, Reportable (..), runAudit)
import HaskLab.Engine (analyzeNumber, findMaxPeriod)
import HaskLab.Query (Command (..), evalQuery, parseCommand)

main :: IO ()
main = do
  putStrLn "HaskLab - Funkcyjny Silnik Analizy Strumieni i Teorii Liczb"
  putStrLn "Wpisz :help, aby zobaczyc dostepne polecenia, lub :quit, aby wyjsc."
  replLoop False

-- | Wspólna, polimorficzna funkcja drukująca wynik (i opcjonalny ślad audytu).
printAudited :: Reportable a => Bool -> Audit a -> IO ()
printAudited traceOn audited = do
  let (result, logs) = runAudit audited
  if traceOn
    then mapM_ (\msg -> putStrLn ("[TRACE] " ++ msg)) logs
    else return ()
  putStrLn (toReport result)

-- | Tekst pomocy dla komendy :help.
helpText :: String
helpText = unlines
  [ "Dostepne polecenia:"
  , "  <agg> take <k> <strumien> [ONP...]   - pierwsze k elementow spelniajacych filtr"
  , "  <agg> upto <lim> <strumien> [ONP...] - elementy <= lim spelniajace filtr"
  , "    <agg>      : list | count | sum | max"
  , "    <strumien> : primes | fib | nat"
  , "    Predykaty  : prime | palindrome <b> | mod <m> <r> | period> <b> <k> | recip>= <k>"
  , "    Operatory  : NOT | AND | OR"
  , "  analyze <n>                          - pelny profil liczby n"
  , "  maxperiod <b> <n>                    - mianowniki d <= n o najdluzszym okresie 1/d w bazie b"
  , "  :trace on | :trace off               - wlaczenie / wylaczenie dziennika Audit"
  , "  :help                                - wyswietlenie tej pomocy"
  , "  :quit                                - zakonczenie programu"
  ]

-- | Cienka, rekurencyjna pętla REPL z niemutowalną flagą traceOn.
replLoop :: Bool -> IO ()
replLoop traceOn = do
  putStr "hasklab> "
  hFlush stdout
  eof <- isEOF
  if eof
    then putStrLn ""
    else do
      line <- getLine
      case parseCommand line of
        Left err -> do
          putStrLn ("[BLAD] " ++ err)
          replLoop traceOn
        Right CmdQuit ->
          putStrLn "Do zobaczenia!"
        Right CmdHelp -> do
          putStrLn helpText
          replLoop traceOn
        Right (CmdTrace newFlag) -> do
          putStrLn ("Tryb trace: " ++ if newFlag then "ON" else "OFF")
          replLoop newFlag
        Right (CmdAnalyze n) -> do
          printAudited traceOn (analyzeNumber n)
          replLoop traceOn
        Right (CmdMaxPeriod b n) -> do
          printAudited traceOn (findMaxPeriod b n)
          replLoop traceOn
        Right (CmdQuery q) -> do
          printAudited traceOn (evalQuery q)
          replLoop traceOn