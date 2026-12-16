module Main (main) where

import Chain
import Options.Applicative
  ( Parser,
    execParser,
    fullDesc,
    header,
    help,
    helper,
    info,
    long,
    metavar,
    short,
    strOption,
    (<**>),
  )
import TextParser (parseDiagramText)

data Arguments = Arguments
  { inputPath :: String
  }

parseInput :: Parser Arguments
parseInput =
  Arguments
    <$> strOption
      ( long "inputPath"
          <> short 'i'
          <> metavar "PATH"
          <> help "Path to input *.txt diagram file."
      )

main :: IO ()
main = do
  args <- execParser options
  content <- readFile (inputPath args)
  case parseDiagramText content of
    Left err -> putStrLn ("PARSE ERROR: " <> err)
    Right diagram ->
      case validate diagram of
        Left err -> putStrLn ("VALIDATION ERROR: " <> err)
        Right () -> print diagram
  where
    options = info (parseInput <**> helper) (fullDesc <> header "Wyvern Dogma")
