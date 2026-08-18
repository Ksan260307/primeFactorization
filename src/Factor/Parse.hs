-- | 入力式のパーサ。@12345@ / @a*b@ / @a^b@ / @2^128+1@ / @(3^5-2)*7@ などを受ける。
module Factor.Parse
  ( parseExpr
  , parseCommand
  , Command(..)
  ) where

import Data.Char (isDigit, isSpace)

data Command = Command
  { cmdValue :: Integer
  , cmdTime  :: Maybe Double
  } deriving (Show, Eq)

-- | 末尾の @--time 秒@ を切り出してから式を評価する。
parseCommand :: String -> Either String Command
parseCommand raw =
  let (exprPart, timePart) = splitTime (normalize raw)
  in case parseExpr exprPart of
       Left e  -> Left e
       Right v -> Right (Command v timePart)

-- | 全角記号などを正規化する。
normalize :: String -> String
normalize = map conv
  where
    conv '×' = '*'
    conv '＊' = '*'
    conv '＾' = '^'
    conv '（' = '('
    conv '）' = ')'
    conv '＋' = '+'
    conv '－' = '-'
    conv ',' = ' '
    conv '_' = ' '
    conv c
      | c >= '０' && c <= '９' = toEnum (fromEnum c - fromEnum '０' + fromEnum '0')
      | otherwise = c

splitTime :: String -> (String, Maybe Double)
splitTime s = case breakOn "--time" s of
  Nothing -> (s, Nothing)
  Just (before, after) ->
    let t = takeWhile (\c -> isDigit c || c == '.') (dropWhile isSpace after)
    in (before, if null t then Nothing else Just (read (fixup t)))
  where
    fixup t = if last t == '.' then init t else t

breakOn :: String -> String -> Maybe (String, String)
breakOn pat = go ""
  where
    go _ [] = Nothing
    go acc s@(c:cs)
      | pat `isPrefix` s = Just (reverse acc, drop (length pat) s)
      | otherwise        = go (c : acc) cs
    isPrefix [] _ = True
    isPrefix _ [] = False
    isPrefix (a:as) (b:bs) = a == b && isPrefix as bs

-- | 式を評価する。整数のみ、+ - * / ^ と括弧に対応。
parseExpr :: String -> Either String Integer
parseExpr src0 =
  let src = normalize src0
  in case expr (filter (not . isSpace) src) of
    Left e -> Left e
    Right (v, rest)
      | null rest -> Right v
      | otherwise -> Left ("解釈できない文字が残っています: " ++ take 12 rest)

type P a = Either String (a, String)

expr :: String -> P Integer
expr s = do
  (t, r) <- term s
  more t r
  where
    more acc ('+':rest) = do (t, r) <- term rest; more (acc + t) r
    more acc ('-':rest) = do (t, r) <- term rest; more (acc - t) r
    more acc rest       = Right (acc, rest)

term :: String -> P Integer
term s = do
  (f, r) <- power s
  more f r
  where
    more acc ('*':rest) = do (f, r) <- power rest; more (acc * f) r
    more acc ('/':rest) = do
      (f, r) <- power rest
      if f == 0 then Left "0 で割ることはできません" else more (acc `div` f) r
    more acc rest = Right (acc, rest)

-- ^ は右結合
power :: String -> P Integer
power s = do
  (b, r) <- unary s
  case r of
    ('^':rest) -> do
      (e, r2) <- power rest
      v <- safePow b e
      Right (v, r2)
    _ -> Right (b, r)

unary :: String -> P Integer
unary ('-':rest) = do (v, r) <- unary rest; Right (negate v, r)
unary ('+':rest) = unary rest
unary s = atom s

atom :: String -> P Integer
atom ('(':rest) = do
  (v, r) <- expr rest
  case r of
    (')':r2) -> Right (v, r2)
    _        -> Left "括弧が閉じていません"
atom s =
  let (ds, rest) = span isDigit s
  in if null ds then Left ("数値が必要です: " ++ take 12 s)
                else Right (read ds, rest)

-- | 冪の暴走を防ぐ（結果が 200000 ビットを超える指定は拒否）。
safePow :: Integer -> Integer -> Either String Integer
safePow b e
  | e < 0 = Left "負の指数には対応していません"
  | e == 0 = Right 1
  | abs b <= 1 = Right (b ^ e)
  | e > 1000000 = Left "指数が大きすぎます"
  | bits > 200000 = Left ("結果が大きすぎます (約 " ++ show (bits `div` 3) ++ " 桁)")
  | otherwise = Right (b ^ e)
  where
    bits = e * toInteger (ilog2 (abs b) + 1)
    ilog2 x = length (takeWhile (<= x) (iterate (* 2) 2))
