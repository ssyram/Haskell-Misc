{-# LANGUAGE Strict #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}
module DevScript where
import System.Console.GetOpt
    ( getOpt, ArgDescr(..), ArgOrder(Permute), OptDescr(..) )
import Control.Monad.Error.Class (MonadError)
import Control.Monad.Writer.Class (MonadWriter)
import Control.Monad (forM_, unless)
import Control.Monad.State.Class (MonadState (..), modify')
import Data.Char (toLower)
import Control.Monad.State.Strict (evalStateT, execStateT, MonadTrans (lift))
import Control.Monad.Except (runExceptT, MonadError (..))
import Data.List (isPrefixOf, find)
import Control.Monad.Writer.Strict (execWriterT)
import Control.Monad.Identity (Identity(runIdentity))
import qualified System.Posix.Escape
import System.Process (callCommand)
import System.Directory
import Control.Monad.Reader (ReaderT(runReaderT), MonadReader (..), asks, MonadIO (liftIO))
import System.FilePath ((</>))
import Control.Monad.RWS.Class (MonadWriter(..))
import System.Exit (exitFailure)
import Control.Monad.Trans.Cont (shiftT, evalContT)
import GHC.Base (when)
import System.Environment (getArgs)


{-
这里进行一些讨论以方便整体代码进行。

本文件主要设计一个命令行脚本，以便用户可以通过命令行来执行 Charon & Eurydice 的开发运行工作流。

最终的设计目的是更便利的可拓展的工作流脚本，同时保证书写时的流畅性。
-}

{-
另外一方面，考虑执行命令的 composition 问题，对于 Charon 和 Eurydice 要执行的命令来说，本质上是一行需要进行复杂功能
组合的 shell 命令。
但是 Shell 命令的组合在 Haskell 中到底是采取什么样的方式来进行更好的刻画呢？
我们先看看到底需要什么内容，列举出需求，这里以更复杂的 Charon 为例：
- Charon 命令关键首先在于选择不同的子命令，有些命令存在分段执行的需求，使用 `--` 进行分割
- 同时，我们需要介入 Charon 执行的具体的命令行参数解析，需要对核心内容进行变换
  所以这里也许说明最好的方法是对 Charon 命令本身进行解析，然后通过解析结果来进行命令的重构造，这样可以最大程度避免所有情况的遗漏。
- 在 Charon 命令外，我们还需要进行额外的包装命令 —— 但是这样的额外包装其实非常难以处理，所以还是直接以命令来直接处理好了

所以目前来说找到的最好的手法是：通过读取不同的命令然后直接分别进行解析

这里的运行模式分为：
- 用户指定：则运行指定的命令
- 用户不指定：则运行默认的开发工作流命令
- 且用户只部分指定 Charon / Eurydice 则只执行 Charon / Eurydice 指定部分，另外部分不执行

分开有不同种类的命令行参数解析器来进行处理，但是相互之间其实是有重叠的，这里就是一个设计难点。
这个地方应该就是 Tagless Final 设计模式可以发挥作用的地方了。
我们设计不同的基础命令集，然后通过不同的实例来进行解析和处理。

这里有个难点：
对于 Charon 和 Eurydice 来说，Eurydice 默认需要执行的地方是 Charon 的输出结果。
但是我们同时允许用户指定不同的输入输出文件。
-}

-- Default parameters for Charon tool
defaultParam_Charon_ExecPath :: String
defaultParam_Charon_ExecPath = "charon"
defaultParam_Charon_OutDest :: String
defaultParam_Charon_OutDest = "charon_out.llbc"
defaultParam_Charon_LogPath :: String
defaultParam_Charon_LogPath = "charon.log"
defaultParam_Charon_OfficialRepo :: String
defaultParam_Charon_OfficialRepo = "https://github.com/AeneasVerif/charon"

-- Default parameters for Eurydice tool
defaultParam_Eurydice_ExecPath :: String
defaultParam_Eurydice_ExecPath = "eurydice"
defaultParam_Eurydice_OutDest :: String
defaultParam_Eurydice_OutDest = "."
defaultParam_Eurydice_LogPath :: String
defaultParam_Eurydice_LogPath = "eurydice.log"
defaultParam_Eurydice_OfficialRepo :: String
defaultParam_Eurydice_OfficialRepo = "https://github.com/AeneasVerif/eurydice"

defaultParam_OfficalRunShiftPath :: FilePath
defaultParam_OfficalRunShiftPath = "official_results"
defaultParam_Krml_OfficialRepo :: String
defaultParam_Krml_OfficialRepo = "https://github.com/FStarLang/karamel"
defaultParam_Hax_OfficialRepo :: String
defaultParam_Hax_OfficialRepo = "https://github.com/AeneasVerif/hax"

------------------------------------------ Helper Functions ------------------------------------------
infixl 0 |>
(|>) :: t1 -> (t1 -> t2) -> t2
x |> f = f x

whenM :: Monad m => m Bool -> m () -> m ()
whenM b action = do
  cond <- b
  when cond action

-- | An helper function to get known options from a list of options and arguments
--   Different from `getOpt`, this function returns the unknown options as well as the remaining arguments
--   I.e., when it encounters `--UNKNOWN` when `--UNKNOWN` is not in the specified options
--   it will return `--UNKNOWN` as remaining arguments instead of recording it as an error.
--   Naturally, the behavior is similar to `getOpt Permute`, i.e., known options can be in any position.
getKnownOpt :: [OptDescr (s -> s)] -> [String] -> ([s -> s], [String], [String])
getKnownOpt options args =
  getKnownOpt options args
  |> execWriterT
  |> runIdentity
  |> \(remaining, opts, errs) -> (opts, remaining, errs)
  where
    getKnownOpt :: (MonadWriter ([String], [s -> s], [String]) m) => [OptDescr (s -> s)] -> [String] -> m ()
    getKnownOpt _options []            = return ()
    getKnownOpt options args@(hd:rest) =
      runExceptT (forM_ options $ processOption args) >>= \case
        -- Shortcut returns -- some options is processed and returns the remaining args
        Left args -> getKnownOpt options args
        -- No options is processed -- record the head as a remaining arg and continue with the rest
        Right ()  -> tellRemaining hd >> getKnownOpt options rest
    tellRemaining :: MonadWriter ([a1], [a2], [a3]) m => a1 -> m ()
    tellRemaining str = tell ([ str ], [], [])
    tellErr :: MonadWriter ([a1], [a2], [a3]) m => a3 -> m ()
    tellErr err = tell ([], [], [ err ])
    processOption :: (MonadError [String] m, MonadWriter ([a], [a2], [String]) m) => [[Char]] -> OptDescr a2 -> m ()
    processOption [] _ = tellErr "Expected argument but got end of input."
    processOption (hd:rest) (Option shorts longs argDesc _)
      | [ '-', shortChar ] <- hd, Just char <- (== shortChar) `find` shorts = processArg [char] Nothing rest argDesc
      | "--" `isPrefixOf` hd, let hd' = drop 2 hd, Just long <- (`isPrefixOf` hd') `find` longs =
        case drop (length long) hd' of
          '=':argVal -> processArg long (Just argVal) rest argDesc
          []         -> processArg long Nothing rest argDesc
          -- Do nothing as this is not an actual match
          _          -> return ()
      -- Otherwise, do nothing and leave the args to the next option
      | otherwise = return ()
    tellOpt :: MonadWriter ([a1], [a2], [a3]) m => a2 -> m ()
    tellOpt f = tell ([], [ f ], [])
    nextRoundWith :: MonadError e m => e -> m a
    nextRoundWith = throwError
    processArg :: (MonadError [String] m, MonadWriter ([a1], [a2], [[Char]]) m) => String -> Maybe String -> [String] -> ArgDescr a2 -> m ()
    processArg flag argCarryOption restArgs = \case
      NoArg f -> do
        tellOpt f
        case argCarryOption of
          Nothing -> return ()
          Just arg -> tellErr $ "Unexpected argument " ++ quote arg ++ " for flag " ++ quote flag ++ "."
        nextRoundWith restArgs
      ReqArg f _ -> case argCarryOption of
        Just arg -> tellOpt (f arg) >> nextRoundWith restArgs
        Nothing  -> case restArgs of
          [] -> tellErr $ "Expected argument after flag " ++ quote flag ++ ", but got end of input."
          (arg:rest) -> tellOpt (f arg) >> nextRoundWith rest
      OptArg f _ -> do
        tellOpt (f argCarryOption)
        nextRoundWith restArgs

shellEscape :: String -> String
shellEscape = System.Posix.Escape.escape

------------------------------------------ Argument Classes ------------------------------------------

-- | Argument for reading output destination
class ArgOutput a where
  -- | Argument for output destination file
  outDest :: String -> a -> a
-- | Argument for reading input source
class ArgInput a where
  -- | Argument for input source file
  inSource :: String -> a -> a
-- | Argument for other miscellaneous options, not covered by other classes
class ArgOther a where
  -- | Argument for other miscellaneous options, *appending at the head of the argument list*
  otherArg :: String -> a -> a
class ArgLogPath a where
  -- | Argument for log file path
  logPath :: String -> a -> a
class ArgMono a where
  -- | Argument for mono option
  mono :: Bool -> a -> a
-- | Common shared arguments for both Charon and Eurydice tools, Charon has a `cargo` mode,
--   which has no input, hence `ArgInput` is not included here.
--   Besides, all tools have output destination and log path arguments along with other miscellaneous arguments.
class (ArgOutput a, ArgOther a, ArgLogPath a) => ArgToolBase a
-- NOTE to ignore the preset-on option
class (ArgToolBase a, ArgMono a) => ArgCharon a where
  subCommand :: String -> a -> a
  internalArg :: String -> a -> a
  preset :: String -> a -> a
-- | Argument class for Eurydice tool, which includes input source argument
class (ArgInput a, ArgToolBase a) => ArgEurydice a
-- | The common argument sets for before Charon & Eurydice specific arguments
class (ArgMono a) => ArgCommonSets a where
  execPath_Charon :: String -> a -> a
  execPath_Eurydice :: String -> a -> a
  pathShift :: FilePath -> a -> a


-- | Provide default Eurydice arguments
defaultEurydiceArgs :: (ArgEurydice a) => a -> a
defaultEurydiceArgs =
  -- The default input source is the Charon output destination
  inSource defaultParam_Charon_OutDest .
  outDest defaultParam_Eurydice_OutDest .
  logPath defaultParam_Eurydice_LogPath

-- | Argument class for Charon tool
defaultCharonArgs :: (ArgCharon a) => a -> a
defaultCharonArgs =
  outDest defaultParam_Charon_OutDest .
  logPath defaultParam_Charon_LogPath

class DefaultVal a where
  defaultVal :: a

{- | The Charon command structure

> ./execPath subCommand --dest outDest --preset=preset [otherArgs...] [-- internalSeq...] [> logPath]
-}
data CharonCommand = CharonCommand
  { charonExecPath :: String
  , charonSubCommand :: String
  , charonOutDest :: String
  , charonInternalSeq :: [String]
  , charonPreset :: String
  , charonMono :: Bool
  , charonLogPath :: Maybe String
  , charonOtherArgs :: [String]
  } deriving (Show, Eq)
instance ArgOutput CharonCommand where
  outDest :: String -> CharonCommand -> CharonCommand
  outDest dest cmd = cmd { charonOutDest = dest }
instance ArgOther CharonCommand where
  otherArg :: String -> CharonCommand -> CharonCommand
  otherArg arg cmd = cmd { charonOtherArgs = arg : charonOtherArgs cmd }
instance ArgLogPath CharonCommand where
  logPath :: String -> CharonCommand -> CharonCommand
  logPath path cmd = cmd { charonLogPath = Just path }
instance ArgToolBase CharonCommand where
instance ArgMono CharonCommand where
  mono :: Bool -> CharonCommand -> CharonCommand
  mono m cmd = cmd { charonMono = m }
instance ArgCharon CharonCommand where
  subCommand :: String -> CharonCommand -> CharonCommand
  subCommand sub cmd = cmd { charonSubCommand = sub }
  internalArg :: String -> CharonCommand -> CharonCommand
  internalArg arg cmd = cmd { charonInternalSeq = arg : charonInternalSeq cmd }
  preset :: String -> CharonCommand -> CharonCommand
  preset p cmd = cmd { charonPreset = p }
instance DefaultVal CharonCommand where
  defaultVal :: CharonCommand
  defaultVal = CharonCommand
    { charonExecPath = defaultParam_Charon_ExecPath
    , charonSubCommand = "cargo"
    , charonOutDest = defaultParam_Charon_OutDest
    , charonInternalSeq = []
    , charonPreset = "eurydice"
    , charonLogPath = Just defaultParam_Charon_LogPath
    , charonOtherArgs = []
    , charonMono = False
    }

{- | The Eurydice command structure

> ./execPath inSource --out outDest [otherArgs...] [> logPath]
-}
data EurydiceCommand = EurydiceCommand
  { eurydiceExecPath :: String
  , eurydiceInSource :: String
  , eurydiceOutDest :: String
  , eurydiceLogPath :: Maybe String
  , eurydiceOtherArgs :: [String]
  } deriving (Show, Eq)
instance ArgInput EurydiceCommand where
  inSource :: String -> EurydiceCommand -> EurydiceCommand
  inSource src cmd = cmd { eurydiceInSource = src }
instance ArgOutput EurydiceCommand where
  outDest :: String -> EurydiceCommand -> EurydiceCommand
  outDest dest cmd = cmd { eurydiceOutDest = dest }
instance ArgOther EurydiceCommand where
  otherArg :: String -> EurydiceCommand -> EurydiceCommand
  otherArg arg cmd = cmd { eurydiceOtherArgs = arg : eurydiceOtherArgs cmd }
instance ArgLogPath EurydiceCommand where
  logPath :: String -> EurydiceCommand -> EurydiceCommand
  logPath path cmd = cmd { eurydiceLogPath = Just path }
instance ArgToolBase EurydiceCommand where
instance ArgEurydice EurydiceCommand where
instance DefaultVal EurydiceCommand where
  defaultVal :: EurydiceCommand
  defaultVal = EurydiceCommand
    { eurydiceExecPath = defaultParam_Eurydice_ExecPath
    , eurydiceInSource = defaultParam_Charon_OutDest
    , eurydiceOutDest = defaultParam_Eurydice_OutDest
    , eurydiceLogPath = Just defaultParam_Eurydice_LogPath
    , eurydiceOtherArgs = []
    }

data ToolsRunCommonOptions = ToolsRunCommonOptions
  { toolExecPath_Charon :: String
  , toolExecPath_Eurydice :: String
  , toolCharonMono :: Maybe Bool
  -- | The output path shift for tools
  , toolPathShift :: FilePath
  } deriving (Show, Eq)
instance ArgMono ToolsRunCommonOptions where
  mono :: Bool -> ToolsRunCommonOptions -> ToolsRunCommonOptions
  mono m opts = opts { toolCharonMono = Just m }
instance ArgCommonSets ToolsRunCommonOptions where
  execPath_Charon :: String -> ToolsRunCommonOptions -> ToolsRunCommonOptions
  execPath_Charon path opts = opts { toolExecPath_Charon = path }
  execPath_Eurydice :: String -> ToolsRunCommonOptions -> ToolsRunCommonOptions
  execPath_Eurydice path opts = opts { toolExecPath_Eurydice = path }
  pathShift :: FilePath -> ToolsRunCommonOptions -> ToolsRunCommonOptions
  pathShift shift opts = opts { toolPathShift = shift }
instance DefaultVal ToolsRunCommonOptions where
  defaultVal :: ToolsRunCommonOptions
  defaultVal = ToolsRunCommonOptions
    { toolExecPath_Charon = defaultParam_Charon_ExecPath
    , toolExecPath_Eurydice = defaultParam_Eurydice_ExecPath
    , toolCharonMono = Nothing
    -- | By default, the output path shift is the current directory
    , toolPathShift = "."
    }

commonOptions :: (ArgCommonSets a) => [OptDescr (a -> a)]
commonOptions =
  [ Option [] ["charon-path"] (ReqArg execPath_Charon "PATH") "Customise the path to Charon executable"
  , Option [] ["eurydice-path"] (ReqArg execPath_Eurydice "PATH") "Customise the path to Eurydice executable"
  , Option [] ["path-shift"] (ReqArg pathShift "PATH") "Path shift for files generated" ]

parseLogPath :: (ArgLogPath a, MonadWriter [String] m, MonadState a m) => [String] -> m [String]
parseLogPath args = do
  -- Break by `>` first to see if there's a log path redirection
  let (cmdArgs, logPathPart) = break (== ">") args
  -- Validity of log path part
  case logPathPart of
    [] -> return ()
    -- This sole element must be `>`, hence no log path provided
    [ _ ] -> tell warnNoLogPath
    _:path:rest -> do
      modify' (logPath path)
      unless (null rest) $ tell warnMoreLogPaths
  return cmdArgs
  where
    warnMoreLogPaths = [ "Warning: in command " ++ quote (unwords args) ++
                         ", more than one log path redirection found, only the first one is considered." ]
    warnNoLogPath = [ "Warning: in command " ++ quote (unwords args) ++
                      ", no log path redirection found, output will not be logged." ]

{- 然后分别设计 Charon 和 Eurydice 的命令解析模块

使用 System.Console.GetOpt 来进行命令行参数的解析 —— 最后发现不行，因为 GetOpt 不能很好地处理未知参数的问题
事实上，我们只处理**一部分** Charon 和 Eurydice 的参数，其他参数都需要原封不动地传递给底层工具。
所以对于一些 --UNKNOWN 的参数，GetOpt 会觉得是未定义的参数从而报错，而我们需要的是把这些参数原封不动地传递下去。
-}
charonOptions :: (ArgCharon a) => [OptDescr (a -> a)]
charonOptions =
  [ Option [] ["dest-file"] (ReqArg outDest "FILE") "Output destination file"
  , Option [] ["preset"] (ReqArg preset "Preset") "Preset option"
  , Option [] ["monomorphize", "mono"] (NoArg (mono True)) "Mono option" ]
-- | Parse Charon command line options into the argument structure
parseCharonOptions :: (ArgCharon a, MonadError String m, MonadWriter [String] m, MonadState a m) => [String] -> m ()
parseCharonOptions args = do
  cmdArgs <- parseLogPath args
  -- Then break by `--` to see if there's an internal argument sequence
  let (mainArgs, internalPart) = break (== "--") cmdArgs
  -- Process internal argument sequence
  case internalPart of
    [] -> return ()
    ( _ : internalSeq ) -> forM_ internalSeq $ modify' . internalArg
  parseMainOptions charonOptions mainArgs >>= \case
    [] -> return ()
    (subCmd : rest) ->
      let modifyCmd = if fmap toLower subCmd `elem` charonSubCommandsList then subCommand  else defaultOrOther defaultCharonArgs in
      modify' (modifyCmd subCmd) >> forM_ rest (modify' . defaultOrOther defaultCharonArgs)
parseCharonCommand :: (MonadWriter [String] m, MonadError [Char] m) => CharonCommand -> [String] -> m CharonCommand
parseCharonCommand (initCmd :: CharonCommand) args =
  flip execStateT initCmd $ parseCharonOptions args

-- | General function to parse main options and returns the remaining un-handled arguments
parseMainOptions :: (MonadState s m, MonadError String m) => [OptDescr (s -> s)] -> [String] -> m [String]
parseMainOptions options mainArgs =
  case getKnownOpt options mainArgs of
    (opts, remaining, []) -> do
      -- Process parsed options
      forM_ opts modify'
      return remaining
    (_, _, errs) -> throwError $ "Error parsing options:\n" ++ unlines errs

-- >>> testParseMainOptions [ "a", "--dest-file", "output.llbc", "cargo", "--", "--flag1", "--flag2", ">", "charon.log" ]
-- Right ["a","cargo","--","--flag1","--flag2",">","charon.log"]
-- >>> testParseMainOptions [ "a", "--dest-file=output.llbc", "cargo" ]
-- Right ["a","cargo"]
-- >>> testParseMainOptions [ "a", "--dest-file" ]
-- Left "Error parsing options:\nExpected argument after flag \"dest-file\", but got end of input.\n"
testParseMainOptions :: [String] -> IO (Either String [String])
testParseMainOptions testArgs = do
  -- let  = [ "a", "b", "-c", "--dest-file", "output.llbc", "cargo", "--", "--flag1", "--flag2", ">", "charon.log" ]
  flip evalStateT (defaultVal :: CharonCommand) $
    runExceptT $
      parseMainOptions charonOptions testArgs

-- | The default function to decide whether the argument is a default argument or other argument
defaultOrOther :: ArgOther a => (a -> a) -> String -> a -> a
defaultOrOther defaultArgs arg
  | fmap toLower arg `elem` defaultStringList = defaultArgs
  | otherwise = otherArg arg
quote :: String -> String
quote s = "\"" ++ s ++ "\""
charonSubCommandsList :: [String]
charonSubCommandsList = [ "cargo", "rustc", "toolchain-path", "pretty-print", "version", "help" ]
defaultStringList :: [String]
defaultStringList = [ "default", "dfl", "d" ]

eurydiceOptions :: (ArgEurydice a) => [OptDescr (a -> a)]
eurydiceOptions =
  [ Option [] ["output"] (ReqArg outDest "FILE") "Output destination file" ]
parseEurydiceOptions :: (ArgEurydice a, MonadError String m, MonadWriter [String] m, MonadState a m) => [String] -> m ()
parseEurydiceOptions args = do
  cmdArgs <- parseLogPath args
  parseMainOptions eurydiceOptions cmdArgs >>= \case
    [] -> throwError "Error: no input source file provided for Eurydice command."
    (inSrc : rest) -> modify' (inSource inSrc) >> forM_ rest (modify' . defaultOrOther defaultEurydiceArgs)
parseEurydiceCommand :: (MonadWriter [String] m, MonadError [Char] m) => EurydiceCommand -> [String] -> m EurydiceCommand
parseEurydiceCommand (initCmd :: EurydiceCommand) args =
  flip execStateT initCmd $ parseEurydiceOptions args

-- | Segment both Charon and Eurydice tool options and returns the main arguments left
--   It returns (remainingArgs, charonArgs, eurydiceArgs)
--   If any of them is not provided, it returns Nothing to indicate that we should not run that tool.
--   If the other is provided -- i.e., the user only wants to run one tool -- then we only run that tool.
--   But if both are not provided, we run both tools with default args.
-- 
-- >>> segmentRunningToolsArgs $ words "--mono -c d --debug > 10 --eurydice d -c --dest-file out.llbc -e -e --out ."
-- (["--mono"],Just ["d","--debug",">","10","--dest-file","out.llbc"],Just ["d","--out","."])
--
-- >>> segmentRunningToolsArgs $ words "-c d --debug > 10"
-- ([],Just ["d","--debug",">","10"],Nothing)
-- 
-- >>> segmentRunningToolsArgs $ words "1 -c 1 -c 2 -e 1 -c 3 -e 2 -c 4 -c 5 -c 6 -c -c -e -e -e 3 -e -c 7 -e"
-- (["1"],Just ["1","2","3","4","5","6","7"],Just ["1","2","3"])
segmentRunningToolsArgs :: [String] -> ([String], Maybe [String], Maybe [String])
segmentRunningToolsArgs args = segmentArgs toMain args
  where
    segmentArgs accThis args
      | Just (this, more) <- untilSegArgs segArg_Charon args =
        segmentArgs accThis this <> segmentArgs toCharon more
      | Just (this, more) <- untilSegArgs segArg_Eurydice args =
        segmentArgs accThis this <> segmentArgs toEurydice more
      | otherwise = accThis args
    toMain this = (this, Nothing, Nothing)
    toCharon this = ([], Just this, Nothing)
    toEurydice this = ([], Nothing, Just this)
    untilSegArgs segArg args
      | (this, more) <- break (`elem` segArg) args, _:rest <- more = Just (this, rest)
      | otherwise = Nothing
    segArg_Charon :: [String]
    segArg_Charon = [ "--charon", "-c" ]
    segArg_Eurydice :: [String]
    segArg_Eurydice = [ "--eurydice", "-e" ]

-- | Given the options, it runs to parse the tools run options
parseToolsRunOptions :: (MonadWriter [String] m, MonadError String m) =>
  [String] -> m (ToolsRunCommonOptions, [String], Maybe CharonCommand, Maybe EurydiceCommand)
parseToolsRunOptions args = do
  let (commonArgs, charonArgs, eurydiceArgs) = segmentRunningToolsArgs args
  (toolsBaseOptions, remaining) <- case getOpt Permute commonOptions commonArgs of
    (opts, remaining, []) -> do
      x <- flip execStateT (defaultVal :: ToolsRunCommonOptions) $ forM_ opts modify'
      return (x, remaining)
    (_, _, errs) -> throwError $ "Error parsing options:\n" ++ unlines errs
  let initCharonArgs = defaultVal { charonExecPath = toolExecPath_Charon toolsBaseOptions }
  initCharonArgs <- case toolCharonMono toolsBaseOptions of
    Just m  -> return $ mono m initCharonArgs
    Nothing -> return initCharonArgs
  charonCmd <- case charonArgs of
    Nothing -> return Nothing
    Just argsCharon -> Just <$> parseCharonCommand initCharonArgs argsCharon
  let initEurydiceArgs = defaultVal { eurydiceExecPath = toolExecPath_Eurydice toolsBaseOptions }
  eurydiceCmd <- case eurydiceArgs of
    Nothing -> return Nothing
    Just argsEurydice -> Just <$> parseEurydiceCommand initEurydiceArgs argsEurydice
  return (toolsBaseOptions, remaining, charonCmd, eurydiceCmd)

-- | Get the shell command representation, to be run by the system shell
class ToShellCommand a where
  toShellCommand :: a -> String
instance ToShellCommand CharonCommand where
  toShellCommand :: CharonCommand -> String
  toShellCommand cmd =
    unwords [
      shellEscape (charonExecPath cmd)  -- Executable path
    , shellEscape (charonSubCommand cmd)  -- Sub-command
    , unwords (map shellEscape (charonOtherArgs cmd))  -- Other arguments
    , "--dest-file", shellEscape (charonOutDest cmd)  -- Output destination
    , "--preset", shellEscape (charonPreset cmd)  -- Preset
    , if charonMono cmd then "--monomorphize" else ""
    , if null (charonInternalSeq cmd) then "" else "-- " ++ unwords (map shellEscape (charonInternalSeq cmd))  -- Internal argument sequence
    , case charonLogPath cmd of
        Nothing -> ""
        Just logPathStr -> "> " ++ shellEscape logPathStr  -- Log path redirection
    ]
instance ToShellCommand EurydiceCommand where
  toShellCommand :: EurydiceCommand -> String
  toShellCommand cmd =
    unwords [
      shellEscape (eurydiceExecPath cmd)  -- Executable path
    , shellEscape (eurydiceInSource cmd)  -- Input source
    , unwords (map shellEscape (eurydiceOtherArgs cmd))  -- Other arguments
    , "--output", shellEscape (eurydiceOutDest cmd)  -- Output destination
    , case eurydiceLogPath cmd of
        Nothing -> ""
        Just logPathStr -> "> " ++ shellEscape logPathStr  -- Log path redirection
    ]

helperString :: String
helperString = unlines
  [ "DevScript: A development script for Charon & Eurydice tools."
  , ""
  , "Usage: devscript [COMMON OPTIONS] [--charon CHARON ARGS...] [--eurydice EURYDICE ARGS...]"
  , ""
  , "If neither --charon nor --eurydice is provided, both tools will be run with default arguments."
  , "If only one of them is provided, only that tool will be run."
  , ""
  , "COMMON OPTIONS:"
  , "  --charon-path PATH         Customise the path to Charon executable"
  , "  --eurydice-path PATH       Customise the path to Eurydice executable"
  , "  --path-shift PATH          Path shift for files generated"
  , ""
  , "CHARON ARGS:"
  , "  See 'charon --help' for details."
  , ""
  , "EURYDICE ARGS:"
  , "  See 'eurydice --help' for details."
  ]

-- | A wrapper monad to handle errors and logging
--   Once an error is thrown, the whole program exits with failure after printing the error message
--   Logging messages are printed to standard output as warnings
newtype ErrIO a = ErrIO { runErrIO :: IO a }
  deriving (Functor, Applicative, Monad)
instance MonadIO ErrIO where
  liftIO :: IO a -> ErrIO a
  liftIO = ErrIO
instance MonadWriter [String] ErrIO where
  tell :: [String] -> ErrIO ()
  tell msgs = liftIO $ forM_ msgs putStrLn
  -- Placeholders
  listen :: ErrIO a -> ErrIO (a, [String])
  listen (ErrIO _) = error "listen not implemented for ErrIO"
  pass :: ErrIO (a, [String] -> [String]) -> ErrIO a
  pass (ErrIO _) = error "pass not implemented for ErrIO"
instance MonadError String ErrIO where
  -- Once an error is thrown, print the error message and exit the whole program
  throwError :: String -> ErrIO a
  throwError errMsg = liftIO $ do
    putStrLn $ "Error: " ++ errMsg
    exitFailure
  catchError :: ErrIO a -> (String -> ErrIO a) -> ErrIO a
  catchError _ _ = error "catchError not implemented for ErrIO"

class ToolsRunningOptions a where
  toPathShift :: a -> FilePath
  toRunCmp :: a -> Bool
  toOfficialShift :: a -> a
  toCharonSinglar :: a -> Maybe FilePath
data ToolsRunningOptions_data = ToolsRunningOptions_data
  { toPathShift_data :: FilePath
  , toRunCmp_data :: Bool
  , toCharonSinglar_data :: Maybe FilePath
  }
instance ToolsRunningOptions ToolsRunningOptions_data where
  toPathShift :: ToolsRunningOptions_data -> FilePath
  toPathShift = toPathShift_data
  toRunCmp :: ToolsRunningOptions_data -> Bool
  toRunCmp = toRunCmp_data
  toOfficialShift :: ToolsRunningOptions_data -> ToolsRunningOptions_data
  toOfficialShift opts = opts { toPathShift_data = defaultParam_OfficalRunShiftPath }
  toCharonSinglar :: ToolsRunningOptions_data -> Maybe FilePath
  toCharonSinglar = toCharonSinglar_data

runTools :: (ToolsRunningOptions r, MonadIO m) => r -> Maybe CharonCommand -> Maybe EurydiceCommand -> m ()
runTools execOptions charonCmd eurydiceCmd = flip runReaderT execOptions $ evalContT $ do
    -- Primitive adjustment for both running
    (charonCmd, eurydiceCmd) <- case (charonCmd, eurydiceCmd) of
      (Nothing, Nothing) -> return (Just (defaultCharonArgs defaultVal), Just (defaultEurydiceArgs defaultVal))
      other -> return other

    shiftT $ \runTools -> do
      whenM (asks toRunCmp) $ do
        -- The cmp run with official shifted paths
        lift $ local toOfficialShift $ runTools ()
      -- Usual run
      lift $ runTools ()

    -- Actual running of the tools
    forM_ charonCmd runCharon
    forM_ eurydiceCmd runEurydice

-- adjustCmd_Charon :: CharonCommand -> m b
adjustCmd_Charon :: (ToolsRunningOptions r, MonadReader r m) => CharonCommand -> m CharonCommand
adjustCmd_Charon cmd =
  shiftPaths_Charon cmd
  >>= adjustRunningSinglar
  where
    shiftPaths_Charon :: (MonadReader r m, ToolsRunningOptions r) => CharonCommand -> m CharonCommand
    shiftPaths_Charon cmd = do
      shiftPath <- asks toPathShift
      let shiftedOutDest = shiftPath </> charonOutDest cmd
          shiftedLogPath = (shiftPath </>) <$> charonLogPath cmd
      return $ cmd { charonOutDest = shiftedOutDest, charonLogPath = shiftedLogPath }

    adjustRunningSinglar :: (MonadReader r m, ToolsRunningOptions r) => CharonCommand -> m CharonCommand
    adjustRunningSinglar cmd = do
      asks toCharonSinglar >>= \case
        Nothing -> return cmd
        Just singlarPath -> do
          return $ cmd {
            charonSubCommand = "rustc",
            charonInternalSeq = singlarPath : charonInternalSeq cmd
          }

adjustCmd_Eurydice :: (MonadReader r m, ToolsRunningOptions r) => EurydiceCommand -> m EurydiceCommand
adjustCmd_Eurydice cmd = do
  shiftPaths_Eurydice cmd
  where
    shiftPaths_Eurydice :: (MonadReader r m, ToolsRunningOptions r) => EurydiceCommand -> m EurydiceCommand
    shiftPaths_Eurydice cmd = do
      shiftPath <- asks toPathShift
      let shiftedInSource = shiftPath </> eurydiceInSource cmd
          shiftedOutDest = shiftPath </> eurydiceOutDest cmd
          shiftedLogPath = (shiftPath </>) <$> eurydiceLogPath cmd
      return $ cmd {
        eurydiceInSource = shiftedInSource,
        eurydiceOutDest = shiftedOutDest,
        eurydiceLogPath = shiftedLogPath
      }

runCharon :: (ToolsRunningOptions r, MonadReader r m, MonadIO m) => CharonCommand -> m ()
runCharon cmd = do
  cmd <- adjustCmd_Charon cmd
  let shellCmd = toShellCommand cmd
  liftIO $ putStrLn $ "Running Charon command: " ++ shellCmd
  liftIO $ callCommand shellCmd

runEurydice :: (MonadReader r m, ToolsRunningOptions r, MonadIO m) => EurydiceCommand -> m ()
runEurydice cmd = do
  cmd <- adjustCmd_Eurydice cmd
  let shellCmd = toShellCommand cmd
  liftIO $ putStrLn $ "Running Eurydice command: " ++ shellCmd
  liftIO $ callCommand shellCmd

{-
总结下来整个运行流程应该是：

拿到所有给的命令行参数：
- 如果是空，则默认运行 Charon 和 Eurydice 的默认命令
- 如果不为空，则先分析 subcommand ，然后分别进入不同的模式
  + 如果找不到对应的 subcommand 则进入默认模式运行
  + 如果找到对应的 subcommand 则进入对应的模式运行

其中默认运行模式和指定 singlar 运行模式下都是执行 charon 和 eurydice 两个工具：
- 先将参数进行分割，分别得到 main args, charon args, eurydice args
- 解析 main args 得到通用运行选项 —— 如果是 singlar 下则允许有 remaining 参数，且这个参数将指向对应的 singlar 文件路径
- 分别解析 charon args 和 eurydice args 得到对应的命令结构
- 分别执行时需要根据当前整体**最终的**运行选项对命令进行进一步调整
  + 包括路径 shift
  + singlar 跑 charon 时需要调整 subcommand 和 internal args
- 之后分别执行 charon 和 eurydice 命令
-}

runDefault :: (MonadWriter [String] m, MonadError String m, MonadIO m) => [String] -> m ()
runDefault args = do
  (toolsRunOptions, remaining, charonCmd, eurydiceCmd) <- parseToolsRunOptions args
  unless (null remaining) $
    liftIO $ putStrLn $ "Warning: unrecognized arguments: " ++ unwords remaining
  let options = commonToRunningOptions toolsRunOptions
  runTools options charonCmd eurydiceCmd

commonToRunningOptions :: ToolsRunCommonOptions -> ToolsRunningOptions_data
commonToRunningOptions opts = ToolsRunningOptions_data
  { toPathShift_data = toolPathShift opts
  , toRunCmp_data = False
  , toCharonSinglar_data = Nothing
  }

runSinglar :: (MonadWriter [String] m, MonadError String m, MonadIO m) => [String] -> m ()
runSinglar args = do
  (toolsRunOptions, remaining, charonCmd, eurydiceCmd) <- parseToolsRunOptions args
  let options = commonToRunningOptions toolsRunOptions
  options <- case remaining of
    [] -> liftIO $ do
      putStrLn "Error: no singlar file path provided for singlar running."
      putStrLn helperString
      exitFailure
    path:rest -> do
      unless (null rest) $
        liftIO $ putStrLn $ "Warning: more than one singlar file path provided, only the first one " ++ quote path ++ " is considered."
      return $ options { toCharonSinglar_data = Just path }
  runTools options charonCmd eurydiceCmd

{-| A reader context for the setup operations

More concretely, under `path/` the following structure will be created:

> path/
>   charon/          # Charon tool repository
>     [hax-dev/]        # Hax repository, possibly linked `../hax`
>   eurydice/        # Eurydice tool repository
>     [charon/]         # Charon repository, possibly linked `../charon`
>     [krml/]           # KaRaMeL repository, possibly linked `../krml`
>   krml/            # KaRaMeL repository
>   hax/             # Hax repository

For Eurydice to be setup, the guide will be executed
-}
class SetupCtx a where
  -- | To get the setup target path, where ALL tools *to be dev* will be placed
  --   Notably, this is an ABSOLUTE path
  setupCtx_ABSpath :: a -> FilePath
  -- | To get the setup Charon repository URL
  setupCtx_repo_Charon :: a -> Maybe String
  -- | To get the setup Eurydice repository URL
  --   If Charon & Krml are NOT provided, use the default settings
  --   Otherwise, Charon / Krml will be registered as a part of Eurydice
  setupCtx_repo_Eurydice :: a -> Maybe String
  -- | To get the setup KaRaMeL repository URL
  setupCtx_repo_Krml :: a -> Maybe String
  -- | To get the setup Hax repository URL, may not be provided
  --   If this is provided, the Hax will be registered as a part of Charon
  setupCtx_repo_Hax :: a -> Maybe String
  -- | Whether to setup the full KaRaMeL, not just for Eurydice
  setupCtx_fullKrmlSetup :: a -> Bool
  -- | Whether to force Hax setup in Charon, instead of just printing a warning
  setupCtx_forceHaxSetupInCharon :: a -> Bool

-- | Call the `make` command with the existing stuff
--   In macOS, if the `make` version is too old, one should call `gmake`
--   Otherwise, just `make`
callMake :: (MonadIO m, ToShellCommand a) => a -> m ()
callMake args = liftIO $ do
  -- Check if gmake is available (common on macOS where make might be too old)
  gMakeExists <- findExecutable "gmake"
  makeCmd <- case gMakeExists of
    Just _ -> return "gmake"
    Nothing -> return "make"

  let cmd = unwords [ makeCmd, toShellCommand args ]
  putStrLn $ "Running make command: " ++ cmd
  callCommand cmd

instance ToShellCommand String where
  toShellCommand :: String -> String
  toShellCommand = shellEscape
instance ToShellCommand [String] where
  toShellCommand :: [String] -> String
  toShellCommand args = unwords (map shellEscape args)


{- Official setup guide for Eurydice from the given repository URL

# Step 1: install OCaml environment. Follow instructions, reload your shell, and make sure
# `eval $(opam env)` has been suitably added to your shell profile.
sudo apt install opam cargo # or brew on OSX
opam init

# Step 2: clone eurydice
git clone https://github.com/AeneasVerif/eurydice
cd eurydice

# Step 3: install dependent projects
# This will clone karamel, charon and libcrux. If you intend to also develop on one of these
# projects, you can symlink your working copy (e.g. `ln -s ../my-charon charon`) instead.
# Note: the invocation for karamel might fail, in which case you want to install all the packages
# in the `depends` field of karamel.opam except fstar. At the time of writing, this means typing:
# opam install ocamlfind batteries zarith stdint yojson ocamlbuild fileutils menhir pprint ulex process fix visitors wasm ppx_deriving ppx_deriving_yojson uucp
make setup-karamel
make setup-charon
make setup-libcrux

# Step 4: ready!
make test
-}
runSetup_Eurydice :: (SetupCtx a, MonadIO m, MonadReader a m) => m ()
runSetup_Eurydice = asks setupCtx_repo_Eurydice >>= \case
  Nothing -> do liftIO $ putStrLn "Eurydice setup skipped."
                return ()
  Just eurydiceRepo -> do {
    path <- asks setupCtx_ABSpath;
    liftIO $ do {
      putStrLn $ "Setting up Eurydice from repository: " ++ eurydiceRepo;
      callCommand $ unwords
        [ "git clone"
        , shellEscape eurydiceRepo
        , shellEscape (path </> "eurydice")
        ];
      setCurrentDirectory (path </> "eurydice")
    };

    checkAddOfficialRemote eurydiceRepo defaultParam_Eurydice_OfficialRepo;

    asks setupCtx_repo_Krml >>= \case {
      Nothing -> callMake "setup-karamel";
      Just krmlRepo -> liftIO $ do {
        putStrLn $ "Setting up KaRaMeL from repository: " ++ krmlRepo;
        createFileLink (".." </> "karamel") (path </> "eurydice" </> "karamel");
        callCommand "opam install --deps-only .";
        callMake "lib/AutoConfig.ml"
      }
    };

    asks setupCtx_repo_Charon >>= \case {
      Nothing -> callMake "setup-charon";
      Just charonRepo -> liftIO $ do {
        putStrLn $ "Setting up Charon from repository: " ++ charonRepo;
        createFileLink (".." </> "charon") (path </> "eurydice" </> "charon");
        callCommand "opam install --deps-only .";
        callMake "test"
      }
    };

    liftIO $ callMake "setup-libcrux";

    liftIO $ callMake "test";
    liftIO $ putStrLn "Eurydice setup completed."
  }

checkAddOfficialRemote :: MonadIO m => String -> String -> m ()
checkAddOfficialRemote repoUrl officialRepo
  | repoUrl == officialRepo ||
    repoUrl == officialRepo ++ ".git" = liftIO $ do
    putStrLn "Origin is official, renaming it to upstream."
    callCommand "git remote rename origin upstream"
  | otherwise = liftIO $ do
    putStrLn $ "Adding official upstream: " ++ repoUrl
    callCommand $ unwords
      [ "git remote add upstream"
      , shellEscape officialRepo
      ]

runSetup_Charon :: (SetupCtx a, MonadIO m, MonadReader a m) => m ()
runSetup_Charon = asks setupCtx_repo_Charon >>= \case
  Nothing -> do liftIO $ putStrLn "Charon setup skipped."
  Just charonRepo -> do {
    path <- asks setupCtx_ABSpath;
    liftIO $ do {
      putStrLn $ "Setting up Charon from repository: " ++ charonRepo;
      callCommand $ unwords
        [ "git clone"
        , shellEscape charonRepo
        , shellEscape (path </> "charon")
        ];
      setCurrentDirectory (path </> "charon")
    };

    checkAddOfficialRemote charonRepo defaultParam_Charon_OfficialRepo;

    asks setupCtx_repo_Hax >>= \case {
      Nothing -> callMake "setup-hax";
      Just _ -> asks setupCtx_forceHaxSetupInCharon >>= \case {
        True -> liftIO $ do {
          undefined "TODO: Implement Hax setup"
        };
        False -> liftIO $ putStrLn "Do not forget to go to charon/charon/Cargo.toml and set the hax link to the dev version. Or, use `--force` to let this script do it for you (please mark `--UNSAFE` to confirm this)."
      }
    };

    liftIO $ callMake "test";
    liftIO $ putStrLn "Charon setup completed."
  }

runWithSubcommand :: (MonadWriter [String] m, MonadError String m, MonadIO m) => [Char] -> [String] -> m ()
runWithSubcommand subCmd args = case fmap toLower subCmd of
  "s" -> runSinglar args
  "singlar" -> runSinglar args
  "single" -> runSinglar args

  _ -> runDefault args

main :: IO ()
main = do
  args <- getArgs
  runErrIO $ case args of
    (subCmd : rest) -> runWithSubcommand subCmd rest
    []              -> runDefault []
