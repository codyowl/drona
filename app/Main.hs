module Main where

import Data.Version (showVersion)
import GHC.Conc (getNumProcessors)
import Paths_drona (version)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.Info (arch, os)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
    args <- getArgs

    case args of
        ["info"]      -> printNodeInfo
        ["--version"] -> putStrLn dronaVersion
        ["--help"]    -> printHelp
        []            -> printHelp
        _             -> do
            hPutStrLn stderr "Invalid command. Use --help."
            exitFailure

dronaVersion :: String
dronaVersion = "Drona " ++ showVersion version

printNodeInfo :: IO ()
printNodeInfo = do
    processors <- getNumProcessors

    putStrLn dronaVersion
    putStrLn "Local Node"
    putStrLn "--------------------------"
    putStrLn $ "Operating System   : " ++ os
    putStrLn $ "CPU Architecture   : " ++ arch
    putStrLn $ "Logical Processors : " ++ show processors

printHelp :: IO ()
printHelp = putStr $ unlines
    [ dronaVersion
    , "Distributed Computing Engine"
    , ""
    , "Usage: drona <command>"
    , ""
    , "Commands:"
    , "  info         Display local node information"
    , "  --version    Display Drona version"
    , "  --help       Display available commands"
    ]