module Hardware
    ( discoverHardware
    , printHardwareInfo
    ) where

import Control.Exception (IOException, try)
import GHC.Conc (getNumProcessors)
import System.Exit (ExitCode(..))
import System.Info (arch, os)
import System.Process (readProcessWithExitCode)
import Text.Printf (printf)
import Text.Read (readMaybe)

data HardwareDetail
    = CPU String Int
    | Memory Integer Integer
    | Disk String Integer Integer
    deriving (Show)

data HardwareInfo = HardwareInfo
    { operatingSystem   :: String
    , cpuArchitecture   :: String
    , logicalProcessors :: Int
    , hardwareDetails   :: Either String [HardwareDetail]
    } deriving (Show)

discoverHardware :: IO HardwareInfo
discoverHardware = do
    processors <- getNumProcessors

    details <- case os of
        "mingw32" -> discoverWindowsHardware
        _         -> return (Left "Extended hardware discovery unavailable.")

    return HardwareInfo
        { operatingSystem   = os
        , cpuArchitecture   = arch
        , logicalProcessors = processors
        , hardwareDetails   = details
        }

discoverWindowsHardware :: IO (Either String [HardwareDetail])
discoverWindowsHardware = do
    result <- try $
        readProcessWithExitCode
            "powershell.exe"
            ["-NoProfile", "-NonInteractive", "-Command", windowsQuery]
            ""

    case result of
        Left err ->
            return (Left (show (err :: IOException)))

        Right (ExitSuccess, output, _) ->
            return (traverse parseHardwareDetail (lines output))

        Right (_, _, err) ->
            return (Left err)

windowsQuery :: String
windowsQuery = unlines
    [ "$ErrorActionPreference = 'Stop'"

    , "Get-CimInstance Win32_Processor | ForEach-Object {"
    , "  'CPU|{0}|{1}' -f $_.Name.Trim(), $_.NumberOfCores"
    , "}"

    , "$memory = Get-CimInstance Win32_OperatingSystem"
    , "'RAM|{0}|{1}' -f $memory.TotalVisibleMemorySize, $memory.FreePhysicalMemory"

    , "Get-CimInstance Win32_LogicalDisk -Filter 'DriveType=3' | ForEach-Object {"
    , "  'DISK|{0}|{1}|{2}' -f $_.DeviceID, $_.Size, $_.FreeSpace"
    , "}"
    ]

splitFields :: String -> [String]
splitFields input =
    case break (== '|') input of
        (field, [])       -> [field]
        (field, _:rest)   -> field : splitFields rest

parseHardwareDetail :: String -> Either String HardwareDetail
parseHardwareDetail input =
    case splitFields input of
        ["CPU", name, cores]
            | Just coreCount <- readMaybe cores ->
                Right (CPU name coreCount)

        ["RAM", total, available]
            | Just totalKiB <- readMaybe total
            , Just availableKiB <- readMaybe available ->
                Right (Memory (totalKiB * 1024) (availableKiB * 1024))

        ["DISK", drive, total, available]
            | Just totalBytes <- readMaybe total
            , Just availableBytes <- readMaybe available ->
                Right (Disk drive totalBytes availableBytes)

        _ -> Left ("Unable to parse hardware information: " ++ input)

formatGiB :: Integer -> String
formatGiB bytes =
    printf "%.2f GiB" (fromIntegral bytes / 1073741824 :: Double)

printHardwareInfo :: HardwareInfo -> IO ()
printHardwareInfo info = do
    putStrLn $ "Operating System   : " ++ operatingSystem info
    putStrLn $ "CPU Architecture   : " ++ cpuArchitecture info
    putStrLn $ "Logical Processors : " ++ show (logicalProcessors info)

    case hardwareDetails info of
        Left err      -> putStrLn err
        Right details -> mapM_ printDetail details

printDetail :: HardwareDetail -> IO ()
printDetail (CPU name cores) = do
    putStrLn $ "\nCPU Model          : " ++ name
    putStrLn $ "Physical Cores     : " ++ show cores

printDetail (Memory total available) = do
    putStrLn $ "\nUsable RAM         : " ++ formatGiB total
    putStrLn $ "Available RAM      : " ++ formatGiB available

printDetail (Disk drive total available) = do
    putStrLn $ "\nDrive              : " ++ drive
    putStrLn $ "Total Storage      : " ++ formatGiB total
    putStrLn $ "Available Storage  : " ++ formatGiB available