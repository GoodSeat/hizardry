module Data.SpellAliases
  ( defaultSpellAliasDir
  , parseSpellAliasText
  , normalizeAliasKey
  , loadSpellAliasesFromDir
  , scenarioDirStem
  ) where

import PreludeL
import Control.Exception (IOException, try)
import Control.Monad (forM)
import Data.Char (isSpace, toLower)
import Data.List (isPrefixOf, isSuffixOf, nubBy, sort)
import qualified Data.Map as Map
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)

-- | Default root directory for player-supplied spell input alias files.
--   - Global aliases:      @spell_aliases/*.txt@
--   - Per-scenario aliases: @spell_aliases/<scenarioIdOrDir>/*.txt@
defaultSpellAliasDir :: FilePath
defaultSpellAliasDir = "spell_aliases"

-- | Normalize an alias key for case-insensitive, whitespace-trimmed,
--   katakana-to-hiragana lookup (consistent with 'Engine.GameAuto.addHiragana').
normalizeAliasKey :: String -> String
normalizeAliasKey =
  map kataToHira . map toLower . trimSpaces
  where
    isSpaceChar c = isSpace c || c == '　'
    trimSpaces = reverse . dropWhile isSpaceChar . reverse . dropWhile isSpaceChar
    kataToHira c
      | c >= 'ァ' && c <= 'ヶ' = toEnum (fromEnum c - 0x60)
      | otherwise              = c

-- | Parse UTF-8 spell alias text in Option B format:
--
--   @
--   # Comments (# or //) and blank lines are ignored
--   heal = dios, ディオス, h
--   fire = halito, ハリト
--   # Template lines with empty right-hand side are safely ignored:
--   sleep =
--   @
--
--   Returns a map from normalized alias key -> canonical official spell name.
parseSpellAliasText :: String -> Map.Map String String
parseSpellAliasText raw =
  let stripped = case raw of
                   ('\xFEFF':rest) -> rest
                   other           -> other
      ls = lines (filter (/= '\r') stripped)
  in foldl parseLine Map.empty ls
  where
    isSpaceChar c = isSpace c || c == '　'
    trim = reverse . dropWhile isSpaceChar . reverse . dropWhile isSpaceChar
    splitAliases [] = []
    splitAliases s  =
      let isSep c = c == ',' || c == '、' || c == '，'
          (tok, rest) = break isSep s
      in tok : case rest of
                 []     -> []
                 (_:rs) -> splitAliases rs
    parseLine acc line =
      let t = trim line
      in if null t || "#" `isPrefixOf` t || "//" `isPrefixOf` t
           then acc
           else case break (== '=') t of
             (_, [])          -> acc
             (lhsRaw, _:rhs)  ->
               let canonical = trim lhsRaw
                   aliases   = filter (not . null) (map normalizeAliasKey (splitAliases rhs))
               in if null canonical || null aliases
                    then acc
                    else foldl (\m a -> Map.insert a canonical m) acc aliases

-- | Extract the directory/archive stem from a scenario path
--   (e.g. @"scenarios/echoes_of_the_endless"@ -> @"echoes_of_the_endless"@,
--    @"scenarios/my_dungeon.hizpack"@ -> @"my_dungeon"@).
scenarioDirStem :: FilePath -> String
scenarioDirStem fp =
  let norm = map (\c -> if c == '\\' then '/' else c) fp
      trimmed = reverse . dropWhile (== '/') . reverse $ norm
      base = reverse . takeWhile (/= '/') . reverse $ trimmed
      low  = map toLower base
  in if ".hizpack" `isSuffixOf` low
       then take (length base - length (".hizpack" :: String)) base
       else base

-- | Load and merge spell aliases from:
--   1. Global files directly under @aliasRoot/*.txt@ (sorted)
--   2. Scenario-specific files under @aliasRoot/<scenarioName>/*.txt@
--   3. Scenario-specific files under @aliasRoot/<dirStem>/*.txt@ (when different)
--   Later entries override earlier ones. Missing directories/files are ignored.
loadSpellAliasesFromDir :: FilePath -> String -> Maybe FilePath -> IO (Map.Map String String)
loadSpellAliasesFromDir aliasRoot scName mScPath = do
  let subNames = nubBy (\a b -> map toLower a == map toLower b) $ filter (not . null) $
        [scName] ++ maybe [] (\p -> [scenarioDirStem p]) mScPath
      targetDirs = aliasRoot : map (\sub -> aliasRoot ++ "/" ++ sub) subNames
  maps <- forM targetDirs loadTxtFilesInDir
  return $ foldl (\acc m -> Map.union m acc) Map.empty maps

loadTxtFilesInDir :: FilePath -> IO (Map.Map String String)
loadTxtFilesInDir dir = do
  ex <- doesDirectoryExist dir
  if not ex
    then return Map.empty
    else do
      eNames <- try (listDirectory dir) :: IO (Either IOException [FilePath])
      case eNames of
        Left _ -> return Map.empty
        Right names -> do
          let txtNames = sort [ n | n <- names, ".txt" `isSuffixOf` map toLower n ]
          maps <- forM txtNames $ \nm -> do
            let fp = dir ++ "/" ++ nm
            isF <- doesFileExist fp
            if not isF
              then return Map.empty
              else do
                eBytes <- try (BS.readFile fp) :: IO (Either IOException BS.ByteString)
                case eBytes of
                  Left _   -> return Map.empty
                  Right bs ->
                    case TE.decodeUtf8' bs of
                      Right t -> return (parseSpellAliasText (T.unpack t))
                      Left  _ -> return Map.empty
          return $ foldl (\acc m -> Map.union m acc) Map.empty maps
