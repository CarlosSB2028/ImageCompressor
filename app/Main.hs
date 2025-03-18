{-
-- EPITECH PROJECT, 2025
-- image_compressor
-- File description:
-- Main
-}

module Main (main) where

import Options.Applicative
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Control.Exception (catch)
import Parser (parseFile)
import KMeans (kMeans)
import Types (Pixel)

data Options = Options
    { optNumColors :: Int
    , optConvergenceLimit :: Double
    , optInputFile :: FilePath
    }

parseOptions :: Parser Options
parseOptions = Options
    <$> option auto
        ( long "n" <> metavar "N"
        <> help "number of colors in the final image" )
    <*> option auto
        ( long "l" <> metavar "L"
        <> help "convergence limit" )
    <*> strOption
        ( long "f" <> metavar "F"
        <> help "path to the file containing the colors of the pixels" )

getOptions :: IO Options
getOptions = execParser opts
  where
    opts = info (parseOptions <**> helper)
        ( fullDesc
        <> progDesc "Compress images by reducing the number of colors"
        <> header "imageCompressor - a pixel color clustering tool" )

main :: IO ()
main = do
    options <- getOptions
    pixels <- loadPixels (optInputFile options)
    processPixels options pixels

loadPixels :: FilePath -> IO [Pixel]
loadPixels filePath = parseFile filePath `catch` \e ->
    hPutStrLn stderr ("Error: " ++ show (e :: IOError)) >> exitFailure

processPixels :: Options -> [Pixel] -> IO ()
processPixels options pixels =
    let colors = map snd pixels in
    case kMeans (optNumColors options) (optConvergenceLimit options) colors of
        Left err -> handleClusteringError err
        Right _ -> putStrLn "Clusters formated successfully!"

handleClusteringError :: String -> IO ()
handleClusteringError err =
    hPutStrLn stderr ("Error: " ++ err) >> exitFailure
