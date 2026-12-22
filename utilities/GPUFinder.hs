module GPUFinder
    ( GPUInfo(..)
    , discoverGPUs
    , printGPUInfo
    ) where

import Control.Exception (IOException, try)
import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import System.Exit (ExitCode(..))
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

data GPUInfo = GPUInfo
    { gpuName          :: String
    , gpuTotalVRAM     :: Maybe Int
    , gpuAvailableVRAM :: Maybe Int
    , gpuUtilization   :: Maybe Int
    , gpuTemperature   :: Maybe Int
    , gpuDriverVersion :: String
    } deriving (Show)

discoverGPUs :: IO (Either String [GPUInfo])
discoverGPUs = do
    result <- try $
        readProcessWithExitCode
            "nvidia-smi"
            [ "--query-gpu=name,memory.total,memory.free,utilization.gpu,temperature.gpu,driver_version"
            , "--format=csv,noheader,nounits"
            ]
            ""

    case result of
        Left err ->
            return (Left (show (err :: IOException)))

        Right (ExitSuccess, output, _) ->
            return (traverse parseGPU (filter (not . null) (lines output)))

        Right (_, _, err) ->
            return (Left err)

parseGPU :: String -> Either String GPUInfo
parseGPU input =
    case map trim (splitCSV input) of
        [name, total, available, utilization, temperature, driver] ->
            Right GPUInfo
                { gpuName          = name
                , gpuTotalVRAM     = readMaybe total
                , gpuAvailableVRAM = readMaybe available
                , gpuUtilization   = readMaybe utilization
                , gpuTemperature   = readMaybe temperature
                , gpuDriverVersion = driver
                }

        _ -> Left ("Unable to parse GPU information: " ++ input)

splitCSV :: String -> [String]
splitCSV input =
    case break (== ',') input of
        (field, [])     -> [field]
        (field, _:rest) -> field : splitCSV rest

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

formatMetric :: String -> Maybe Int -> String
formatMetric unit =
    maybe "Unavailable" (\value -> show value ++ unit)

printGPUInfo :: Either String [GPUInfo] -> IO ()
printGPUInfo result = do
    putStrLn "\nGPU Information"
    putStrLn "--------------------------"

    case result of
        Left err ->
            putStrLn $ "GPU discovery unavailable: " ++ err

        Right [] ->
            putStrLn "No NVIDIA GPUs detected."

        Right gpus ->
            mapM_ printGPU gpus

printGPU :: GPUInfo -> IO ()
printGPU gpu = do
    putStrLn $ "\nGPU Model      : " ++ gpuName gpu
    putStrLn $ "Total VRAM     : " ++ formatMetric " MiB" (gpuTotalVRAM gpu)
    putStrLn $ "Available VRAM : " ++ formatMetric " MiB" (gpuAvailableVRAM gpu)
    putStrLn $ "Utilization    : " ++ formatMetric "%" (gpuUtilization gpu)
    putStrLn $ "Temperature    : " ++ formatMetric " C" (gpuTemperature gpu)
    putStrLn $ "Driver Version : " ++ gpuDriverVersion gpu