-- | 依存パッケージを増やさないための最小限の JSON エンコーダ/デコーダ。
module Factor.JSON
  ( JValue(..)
  , render
  , parseJSON
  , lookupJ
  , asString
  , asNumber
  ) where

import Data.Char (chr, isDigit, isHexDigit, isSpace, ord)
import Data.List (intercalate)
import Numeric (readHex, showHex)

data JValue
  = JNull
  | JBool Bool
  | JNum Double
  | JInt Integer
  | JStr String
  | JArr [JValue]
  | JObj [(String, JValue)]
  deriving (Show, Eq)

-- ---------------------------------------------------------------------------
-- エンコード
-- ---------------------------------------------------------------------------

render :: JValue -> String
render JNull      = "null"
render (JBool b)  = if b then "true" else "false"
render (JInt i)   = show i
render (JNum d)
  | isNaN d || isInfinite d = "null"
  | otherwise = show d
render (JStr s)   = renderString s
render (JArr xs)  = "[" ++ intercalate "," (map render xs) ++ "]"
render (JObj kvs) =
  "{" ++ intercalate "," [ renderString k ++ ":" ++ render v | (k, v) <- kvs ] ++ "}"

renderString :: String -> String
renderString s = '"' : concatMap esc s ++ "\""
  where
    esc '"'  = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c
      | ord c < 0x20 = "\\u" ++ pad (showHex (ord c) "")
      | otherwise    = [c]
    pad h = replicate (4 - length h) '0' ++ h

-- ---------------------------------------------------------------------------
-- デコード
-- ---------------------------------------------------------------------------

parseJSON :: String -> Maybe JValue
parseJSON s = case value (skip s) of
  Just (v, rest) | all isSpace rest -> Just v
  _ -> Nothing

skip :: String -> String
skip = dropWhile isSpace

value :: String -> Maybe (JValue, String)
value s = case s of
  ('n':'u':'l':'l':r)         -> Just (JNull, r)
  ('t':'r':'u':'e':r)         -> Just (JBool True, r)
  ('f':'a':'l':'s':'e':r)     -> Just (JBool False, r)
  ('"':r)                     -> fmap (\(str, r') -> (JStr str, r')) (string r "")
  ('[':r)                     -> array (skip r) []
  ('{':r)                     -> object (skip r) []
  _                           -> number s

string :: String -> String -> Maybe (String, String)
string [] _ = Nothing
string ('"':r) acc = Just (reverse acc, r)
string ('\\':c:r) acc = case c of
  '"'  -> string r ('"' : acc)
  '\\' -> string r ('\\' : acc)
  '/'  -> string r ('/' : acc)
  'n'  -> string r ('\n' : acc)
  'r'  -> string r ('\r' : acc)
  't'  -> string r ('\t' : acc)
  'b'  -> string r ('\b' : acc)
  'f'  -> string r ('\f' : acc)
  'u'  -> case splitAt 4 r of
    (h, r') | length h == 4 && all isHexDigit h ->
      case readHex h of
        [(n, "")] -> string r' (chr n : acc)
        _         -> Nothing
    _ -> Nothing
  _ -> Nothing
string (c:r) acc = string r (c : acc)

-- 空配列のときだけ ']' を許し、カンマの後は必ず値を要求する
array :: String -> [JValue] -> Maybe (JValue, String)
array (']':r) [] = Just (JArr [], r)
array s acc = do
  (v, r) <- value s
  case skip r of
    (',':r2) -> array (skip r2) (v : acc)
    (']':r2) -> Just (JArr (reverse (v : acc)), r2)
    _        -> Nothing

object :: String -> [(String, JValue)] -> Maybe (JValue, String)
object ('}':r) [] = Just (JObj [], r)
object ('"':r) acc = do
  (k, r1) <- string r ""
  case skip r1 of
    (':':r2) -> do
      (v, r3) <- value (skip r2)
      case skip r3 of
        (',':r4) -> object (skip r4) ((k, v) : acc)
        ('}':r4) -> Just (JObj (reverse ((k, v) : acc)), r4)
        _        -> Nothing
    _ -> Nothing
object _ _ = Nothing

number :: String -> Maybe (JValue, String)
number s =
  let (sign, s1) = case s of
        ('-':r) -> ("-", r)
        _       -> ("", s)
      (intPart, s2) = span isDigit s1
      (fracPart, s3) = case s2 of
        ('.':r) -> let (d, r') = span isDigit r in ('.' : d, r')
        _       -> ("", s2)
      (expPart, s4) = case s3 of
        (e:r) | e `elem` "eE" ->
          let (sg, r1) = case r of
                ('+':x) -> ("+", x)
                ('-':x) -> ("-", x)
                _       -> ("", r)
              (d, r2) = span isDigit r1
          in if null d then ("", s3) else ('e' : sg ++ d, r2)
        _ -> ("", s3)
  in if null intPart then Nothing
     else if null fracPart && null expPart
            then Just (JInt (read (sign ++ intPart)), s4)
            else Just (JNum (read (sign ++ intPart ++ pad fracPart ++ expPart)), s4)
  where
    pad "" = ""
    pad "." = ".0"
    pad p = p

-- ---------------------------------------------------------------------------
-- 取り出しヘルパ
-- ---------------------------------------------------------------------------

lookupJ :: String -> JValue -> Maybe JValue
lookupJ k (JObj kvs) = lookup k kvs
lookupJ _ _ = Nothing

asString :: JValue -> Maybe String
asString (JStr s) = Just s
asString (JInt i) = Just (show i)
asString _ = Nothing

asNumber :: JValue -> Maybe Double
asNumber (JNum d) = Just d
asNumber (JInt i) = Just (fromInteger i)
asNumber (JStr s) = case reads s of
  [(d, "")] -> Just d
  _ -> Nothing
asNumber _ = Nothing
