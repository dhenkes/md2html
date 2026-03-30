module Main (main) where

import System.Environment (getArgs)
import System.Directory (listDirectory, doesDirectoryExist, createDirectoryIfMissing)
import System.FilePath (takeDirectory, replaceExtension, (</>), makeRelative)
import Data.List (isSuffixOf)

import Renderer (convertDocument)

isMdFile :: String -> Bool
isMdFile "" = False
isMdFile path = ".md" `isSuffixOf` path

findMdFiles :: FilePath -> IO [FilePath]
findMdFiles dir = do
  entries <- listDirectory dir
  let fullPaths = map (dir </>) entries
  results <- mapM processEntry fullPaths
  return (concat results)
  where
    processEntry path = do
      isDir <- doesDirectoryExist path
      if isDir
        then findMdFiles path
        else if isMdFile path
          then return [path]
          else return []

processFile :: FilePath -> FilePath -> FilePath -> IO ()
processFile inputPath outputPath file = do
  let relativePath = makeRelative inputPath file
  let outPath = outputPath </> replaceExtension relativePath ".html"
  createDirectoryIfMissing True (takeDirectory outPath)
  content <- readFile file
  let html = convertDocument content
  writeFile outPath html

parseArgs :: [String] -> Either String (FilePath, FilePath)
parseArgs ("-i" : inputDir : "-o" : outputDir : _) = Right (inputDir, outputDir)
parseArgs _ = Left "Usage: md2html -i <input-dir> -o <output-dir>"

validateArgs :: [String] -> IO (Either String (FilePath, FilePath))
validateArgs args =
  case parseArgs args of
    Left msg -> return (Left msg)
    Right (inputDir, outputDir) -> do
      exists <- doesDirectoryExist inputDir
      if exists
        then return (Right (inputDir, outputDir))
        else return (Left "Input directory does not exist")

main :: IO ()
main = do
  args <- getArgs
  result <- validateArgs args
  case result of
    Right (inputDir, outputDir) -> do
      files <- findMdFiles inputDir
      mapM_ (processFile inputDir outputDir) files
    Left msg -> do
      putStrLn msg
