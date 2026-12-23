module Main where

import Data.Version (showVersion)
import Hardware (discoverHardware, printHardwareInfo)
import Paths_drona (version)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import GPUFinder (discoverGPUs, printGPUInfo)
import CPUBenchmark (runCPUBenchmark)

main :: IO ()
main = do
    args <- getArgs

    case args of
        ["benchmark"] -> runCPUBenchmark
        ["gpu"] -> discoverGPUs >>= printGPUInfo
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
    putStrLn dronaVersion
    putStrLn "Local Node"
    putStrLn "--------------------------"

    hardware <- discoverHardware
    printHardwareInfo hardware

    gpus <- discoverGPUs
    printGPUInfo gpus

printHelp :: IO ()
printHelp = putStr $ unlines
    [ dronaVersion
    , "  benchmark    Run CPU performance benchmark"
    , "Distributed Computing Engine"
    , ""
    , "Usage: drona <command>"
    , ""
    , "Commands:"
    , "  info         Display local node information"
    , "  --version    Display Drona version"
    , "  --help       Display available commands"
    ]