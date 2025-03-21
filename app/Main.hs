{-
-- EPITECH PROJECT, 2025
-- image_compressor
-- File description:
-- Main
-}

module Main (main) where

import CLI (Options(..), getOptions, loadPixels, processPixels)

main :: IO ()
main = do
    options <- getOptions
    pixels <- loadPixels (optInputFile options)
    processPixels options pixels
