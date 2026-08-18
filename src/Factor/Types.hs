-- | エンジン全体で共有する型。
module Factor.Types
  ( Logger
  , silentLogger
  , Config(..)
  , defaultConfig
  , FactorResult(..)
  , Deadline
  ) where

-- | 進捗メッセージの出力先（CLI は stdout、サーバはログ配列に溜める）。
type Logger = String -> IO ()

silentLogger :: Logger
silentLogger _ = return ()

-- | 単調増加時計 (GHC.Clock.getMonotonicTime) 基準の締切秒。
type Deadline = Double

data Config = Config
  { cfgWorkers    :: !Int     -- ^ 並列ワーカー数（既定: 論理コア数）
  , cfgBudget     :: !Double  -- ^ 全体の時間予算（秒）
  , cfgUseSIQS    :: !Bool    -- ^ SIQS を使うか
  , cfgSIQSMaxDig :: !Int     -- ^ SIQS を起動する合成数の最大桁数
  , cfgVerbose    :: !Bool
  } deriving (Show)

defaultConfig :: Config
defaultConfig = Config
  { cfgWorkers    = 1
  , cfgBudget     = 120
  , cfgUseSIQS    = True
  , cfgSIQSMaxDig = 110
  , cfgVerbose    = True
  }

data FactorResult = FactorResult
  { frFactors    :: [Integer]  -- ^ 確定した素因数（重複込み・昇順）
  , frUnresolved :: [Integer]  -- ^ 予算内に分解できなかった合成数
  , frElapsed    :: Double     -- ^ 所要秒
  } deriving (Show, Eq)
