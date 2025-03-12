{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-NAN-4-1-compressor-carlos.so-buaro
-- File description:
-- boostrap
-}

import Data.Maybe (mapMaybe)
import Data.List (minimumBy, delete, sortOn, lines, foldl')
import Data.Ord (comparing)
import Codec.Picture
import System.IO (writeFile, readFile)
import Text.Read (readMaybe)
import Data.Word (Word8)
import Control.Exception (catch, SomeException)
import Control.Concurrent (threadDelay)
import Text.Parsec
import Text.Parsec.String (Parser)
import qualified Data.Map as Map

-- Fonction pour calculer la distance entre deux points (r, g, b)
distance :: (Double, Double, Double) -> (Double, Double, Double) -> Double
distance (x1, y1, z1) (x2, y2, z2) = sqrt ((x2 - x1) ** 2 + (y2 - y1) ** 2 + (z2 - z1) ** 2)

-- Fonction pour trouver le pixel le plus proche
closest :: [(Double, Double, Double)] -> (Double, Double, Double) -> (Double, Double, Double)
closest list target = minimumBy (comparing (distance target)) list

-- Somme des distances entre un point et une liste de points
sumDistances :: [(Double, Double, Double)] -> (Double, Double, Double) -> Double
sumDistances list v = sum [distance v p | p <- list, p /= v]

-- Retirer les outliers
removeOutliers :: [(Double, Double, Double)] -> [(Double, Double, Double)]
removeOutliers list =
    let sorted = reverse $ sortOn (sumDistances list) list
    in foldl' (\acc v -> delete v acc) list (take 5 sorted)

-- Extraction des pixels du fichier et enregistrement
extractAndSavePixels :: FilePath -> FilePath -> IO ()
extractAndSavePixels inputPath outputPath = do
    img <- readImage inputPath
    case img of
        Left err -> putStrLn ("Erreur : " ++ err)
        Right dynImg -> do
            let imgRGB8 = convertRGB8 dynImg
            let width = imageWidth imgRGB8
            let height = imageHeight imgRGB8
            writeFile outputPath $ unlines $
                [ show (x, y, pixelAt imgRGB8 x y) | x <- [0..width-1], y <- [0..height-1]]
            putStrLn $ "Pixels enregistrés dans " ++ outputPath

-- Trier les pixels par leur composante rouge (r)
sortPixels :: Image PixelRGB8 -> Image PixelRGB8
sortPixels img =
    let pixels = [pixelAt img x y | y <- [0..imageHeight img-1], x <- [0..imageWidth img-1]]
        sortedPixels = sortOn (\(PixelRGB8 r _ _) -> r) pixels
        imgSorted = generateImage (\x y -> sortedPixels !! (y * imageWidth img + x)) (imageWidth img) (imageHeight img)
    in imgSorted

-- Reconstruction de l'image à partir du fichier de pixels optimisé
recreateImageOptimized :: FilePath -> FilePath -> IO ()
recreateImageOptimized inputPath outputPath = do
    putStrLn "Début de la lecture du fichier..."
    contents <- readFile inputPath
    let pixels = mapMaybe parsePixel (lines contents)

    -- Calcul des dimensions de l'image
    let (width, height) = foldl' (\(maxX, maxY) (x, y, _) -> (max maxX x, max maxY y)) (0, 0) pixels
    putStrLn $ "Dimensions de l'image calculées : " ++ show (width + 1, height + 1)
    putStrLn $ "Nombre total de pixels à traiter : " ++ show ((width + 1) * (height + 1))

    -- Optimisation de la recherche des pixels avec un Map
    let pixelMap = Map.fromList [((x, y), (r, g, b)) | (x, y, (r, g, b)) <- pixels]
    putStrLn "Reconstruction de l'image..."
    
    -- Reconstruction de l'image à partir du Map
    let img = generateImage
                (\x y -> case Map.lookup (x, y) pixelMap of
                           Just (r, g, b) -> PixelRGB8 (fromIntegral r) (fromIntegral g) (fromIntegral b)
                           Nothing -> PixelRGB8 0 0 0)  -- Valeur par défaut en cas d'absence
                (width + 1) (height + 1)
    
    putStrLn "Image reconstruite, sauvegarde de l'image..."
    savePngImage outputPath (ImageRGB8 img)
    putStrLn $ "Image sauvegardée sous " ++ outputPath

-- Fonction pour analyser un pixel
parsePixel :: String -> Maybe (Int, Int, (Int, Int, Int))
parsePixel str = case parse pixelParser "" str of
    Left _  -> Nothing
    Right p -> Just p

-- Parser pour les pixels
pixelParser :: Parser (Int, Int, (Int, Int, Int))
pixelParser = do
    _ <- char '('
    x <- read <$> many1 digit
    _ <- char ','
    y <- read <$> many1 digit
    _ <- string ",PixelRGB8 "
    r <- read <$> many1 digit
    _ <- char ' '
    g <- read <$> many1 digit
    _ <- char ' '
    b <- read <$> many1 digit
    _ <- char ')'
    return (x, y, (r, g, b))

-- Exemple de fonction qui génère une image et la sauvegarde
generateAndSaveImage :: String -> String -> IO ()
generateAndSaveImage inputPath outputPath = do
  let width = 100
      height = 100
      image = generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 128) width height
  writePng outputPath image

invertColors :: Image PixelRGB8 -> Image PixelRGB8
invertColors img = generateImage invertPixel (imageWidth img) (imageHeight img)
  where
    -- Inverser une couleur (r, g, b)
    invertPixel x y =
        let (PixelRGB8 r g b) = pixelAt img x y
        in PixelRGB8 (255 - r) (255 - g) (255 - b)

-- Fonction pour créer un fichier pixels.png à partir d'une image de base
createPixelsFile :: FilePath -> FilePath -> IO ()
createPixelsFile inputPath outputPath = do
    -- Lire l'image de base (chat.png)
    img <- readImage inputPath
    case img of
        Left err -> putStrLn ("Erreur lors de la lecture de l'image : " ++ err)
        Right dynImg -> do
            let imgRGB8 = convertRGB8 dynImg
            -- Sauvegarder cette image dans pixels.png
            savePngImage outputPath (ImageRGB8 imgRGB8)
            putStrLn $ "Image sauvegardée sous " ++ outputPath

-- Fonction pour modifier les pixels de pixels.png en inversant les couleurs
modifyImage :: FilePath -> IO ()
modifyImage inputPath = do
    -- Lire l'image pixels.png
    img <- readImage inputPath
    case img of
        Left err -> putStrLn ("Erreur lors de la lecture de l'image : " ++ err)
        Right dynImg -> do
            let imgRGB8 = convertRGB8 dynImg
            -- Inverser les couleurs de l'image
            let invertedImg = invertColors imgRGB8
            -- Sauvegarder l'image modifiée dans le même fichier
            savePngImage inputPath (ImageRGB8 invertedImg)
            putStrLn $ "Image modifiée et sauvegardée sous " ++ inputPath

-- Fonction pour dupliquer l'image modifiée dans un nouveau fichier
duplicateImage :: FilePath -> FilePath -> IO ()
duplicateImage inputPath outputPath = do
    -- Lire l'image modifiée
    img <- readImage inputPath
    case img of
        Left err -> putStrLn ("Erreur lors de la lecture de l'image : " ++ err)
        Right dynImg -> do
            let imgRGB8 = convertRGB8 dynImg
            -- Sauvegarder l'image dupliquée dans file.png
            savePngImage outputPath (ImageRGB8 imgRGB8)
            putStrLn $ "Image dupliquée sous " ++ outputPath

-- Fonction principale
main :: IO ()
main = do
    let baseImagePath = "chat2.jpg"       -- Image de base (chat.png)
    let pixelsFilePath = "chat2_modifier.png"    -- Fichier pixels.png à créer
    let duplicatedImagePath = "chat2_dupliquer.png" -- Image dupliquée (file.png)

    createPixelsFile baseImagePath pixelsFilePath
    duplicateImage pixelsFilePath duplicatedImagePath
    modifyImage pixelsFilePath
