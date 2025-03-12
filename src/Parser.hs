{-
-- EPITECH PROJECT, 2025
-- image_compressor
-- File description:
-- Parser
-}

module Parser (
    parseFile
) where

import Types (Point, Color, Pixel)

parseFile :: FilePath -> IO [Pixel]
parseFile path = do
    content <- readFile path
    case parsePixels content of
        Left err -> error $ "Error parsing file: " ++ err
        Right pixels -> return pixels

parsePixels :: String -> Either String [Pixel]
parsePixels str =
    let fileLines = filter (not . null) $ lines str
    in mapM parseLine fileLines

parseLine :: String -> Either String Pixel
parseLine line = do
    let parts = words line
    case parts of
        (pointStr:colorStr:_) -> do
            point <- parsePoint pointStr
            color <- parseColor colorStr
            return (point, color)
        _ -> Left $ "Invalid line format: " ++ line

parsePoint :: String -> Either String Point
parsePoint str =
    case reads str :: [(Point, String)] of
        [(point, "")] -> Right point
        _ -> Left $ "Invalid point format: " ++ str

parseColor :: String -> Either String Color
parseColor str =
    case reads str :: [(Color, String)] of
        [(color, "")] -> validateColor color
        _ -> Left $ "Invalid color format: " ++ str

validateColor :: Color -> Either String Color
validateColor c@(r, g, b)
    | all (\x -> x >= 0 && x <= 255) [r, g, b] = Right c
    | otherwise = Left $ "Color components must be between 0 and 255: " ++
        show c
