module HLocker.DepVersion (depVersion) where

import Language.Haskell.TH ( runIO, Name, Q, Exp, namePackage )
import Language.Haskell.TH.Syntax ( Lift(lift) )
--import Hledger
import Data.Char

-- | Версия пакета, в котором определено переданное имя.
depVersion :: Name -> Q Exp
depVersion n = case namePackage n of
  Nothing   -> fail ("no package for " ++ show n)
  Just unit -> lift (parseUnit unit)

-- "aeson-2.2.3.0-3f9a1c..." -> "2.2.3.0"
parseUnit :: String -> String
parseUnit unit =
  case [s | s <- reverse (splitOn '-' unit), isVer s] of
    (v:_) -> v
    []    -> unit          -- wired-in пакеты (base и т.п.) идут без версии
  where
    isVer s = not (null s) && all (\c -> isDigit c || c == '.') s && any isDigit s
    splitOn c s = case break (== c) s of
      (a, _:rest) -> a : splitOn c rest
      (a, [])     -> [a]
