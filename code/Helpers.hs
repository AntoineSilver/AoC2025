module Helpers (Parser, parseFile) where

import           Data.Text       (Text)
import qualified Data.Text.IO    as Txt.IO
import           Data.Void       (Void)
import           Text.Megaparsec

type Parser a = Parsec Void Text a

-- ANCHOR: parseFile
parseFile :: Parser a -> FilePath -> IO a
parseFile parser file = do
  input <- Txt.IO.readFile file
  case parse parser file input of
    -- Error case:
    Left err  -> ioError $ userError $ errorBundlePretty err
    -- Success case:
    Right res -> return res
-- ANCHOR_END: parseFile
