-- | 分解結果の整形（CLI とサーバで共有）。
module Factor.Report
  ( groupFactors
  , resultJSON
  , errorJSON
  ) where

import Factor.JSON
import Factor.Types (FactorResult(..))

-- | 重複を指数にまとめる。
groupFactors :: [Integer] -> [(Integer, Int)]
groupFactors = foldr step []
  where
    step p ((q, e) : rest) | p == q = (q, e + 1) : rest
    step p acc = (p, 1) : acc

resultJSON :: String -> Integer -> FactorResult -> [String] -> JValue
resultJSON input target fr logs = JObj
  [ ("ok", JBool True)
  , ("input", JStr input)
  , ("value", JStr (show target))
  , ("digits", JInt (toInteger (length (show target))))
  , ("bits", JInt (toInteger (bitsOf target)))
  , ("prime", JBool isPrimeResult)
  , ("factors", JArr [ JObj [ ("prime", JStr (show p))
                            , ("digits", JInt (toInteger (length (show p))))
                            , ("exponent", JInt (toInteger e)) ]
                     | (p, e) <- groupFactors (frFactors fr) ])
  , ("unresolved", JArr [ JObj [ ("value", JStr (show u))
                               , ("digits", JInt (toInteger (length (show u)))) ]
                        | u <- frUnresolved fr ])
  , ("complete", JBool (null (frUnresolved fr)))
  , ("verified", JBool (product (frFactors fr ++ frUnresolved fr) == target))
  , ("elapsed", JNum (frElapsed fr))
  , ("log", JArr (map JStr logs))
  ]
  where
    isPrimeResult = frFactors fr == [target] && null (frUnresolved fr)
    bitsOf x = length (takeWhile (<= x) (iterate (* 2) 1))

errorJSON :: String -> JValue
errorJSON msg = JObj [("ok", JBool False), ("error", JStr msg)]
