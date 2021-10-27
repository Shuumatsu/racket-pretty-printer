{-# LANGUAGE OverloadedStrings #-}

module Main where

import Data.Attoparsec.Text (endOfInput, parseOnly)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import Data.Text.Prettyprint.Doc
  ( LayoutOptions (..),
    PageWidth (..),
    layoutPretty,
    pretty,
  )
import Data.Text.Prettyprint.Doc.Render.Text (renderStrict)
import Options.Applicative (execParser)
import Opts (Input (..), Opts (..), optsInfo)
import Parser (parseProg)
import Pretty ()
import System.Exit (die)

readContents :: Input -> IO Text
readContents (FileInput path _) = Text.IO.readFile path
readContents StdInput = Text.IO.getContents

main :: IO ()
main = do
  options <- execParser optsInfo
  let input = optsInput options
      layoutOptions = LayoutOptions (AvailablePerLine (optsWidth options) (optsRibbon options))
      render = renderStrict . layoutPretty layoutOptions . pretty
  contents <- Text.strip <$> readContents input
  case parseOnly (parseProg <* endOfInput) contents of
    Left message -> die message
    Right expressions -> do
      let formatted = Text.intercalate "\n\n" (map render expressions)
      case input of
        FileInput path True -> Text.IO.writeFile path formatted
        _ -> Text.IO.putStrLn formatted
