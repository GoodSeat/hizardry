{-# LANGUAGE OverloadedStrings #-}
module BuiltinPictures
  ( defaultBuiltinPictureDir
  , parsePictureAaText
  , loadBuiltinPictureMap
  , loadBuiltinPictureById
  , builtinPicFromMap
  , loadBuiltinPicFn
  , pic
  ) where

import PreludeL
import Control.Exception (SomeException, try)
import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.List (isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

import Control.CUI (Craphic, clip, diff, fromTexts, fromTextsA, fromTextsSGR, translate, xor)
import Data.Primitive (PictureID(..), PictureInf(..))

-- | Default directory holding externalized engine RTP ASCII art (`<id>.txt`).
defaultBuiltinPictureDir :: FilePath
defaultBuiltinPictureDir = "res/pictures"

-- | Parse a UTF-8 ASCII art `.txt` file into a 'Craphic'.
--
--   Plain `.txt` files default to:
--     - blank/transparent char: `' '`
--     - foreground SGR attribute: `'w'`
--     - vertical alignment: bottom-aligned to 40 rows
--
--   An optional first line `@hizardry-aa blank=<c|space> color=<c|none> align=<top|bottom>`
--   and optional `@sgr` section separator allow preserving exact primitive metadata
--   (such as transparent `#` frames, blue `'B'` town backgrounds, or multi-color SGR masks).
parsePictureAaText :: T.Text -> Craphic
parsePictureAaText tx =
  let rawLines = map (filter (/= '\r')) (lines (T.unpack tx))
      (blankCh, mColor, alignBottom, bodyLines) = case rawLines of
        (hdr : rest) | "@hizardry-aa " `isPrefixOf` hdr ->
          let (b, c, a) = parseHeader (drop (length ("@hizardry-aa " :: String)) hdr)
          in (b, c, a, rest)
        _ -> (' ', Just 'w', True, rawLines)
      (artLines0, sgrLines0) = case break (== "@sgr") bodyLines of
        (a, _ : s) -> (a, s)
        (a, [])    -> (a, [])
      pad40 ls =
        if alignBottom && length ls < 40
          then replicate (40 - length ls) "" ++ ls
          else ls
      artLines = pad40 artLines0
      sgrLines = if null sgrLines0 then [] else pad40 sgrLines0
  in if not (null sgrLines)
       then fromTextsSGR blankCh artLines sgrLines
       else case mColor of
         Just col -> fromTextsA blankCh col artLines
         Nothing  -> fromTexts blankCh artLines
  where
    parseHeader :: String -> (Char, Maybe Char, Bool)
    parseHeader s = foldl applyTok (' ', Just 'w', True) (words s)

    applyTok :: (Char, Maybe Char, Bool) -> String -> (Char, Maybe Char, Bool)
    applyTok (b, c, a) tok = case break (== '=') tok of
      ("blank", '=' : val) ->
        let b' = case val of
              "space" -> ' '
              (ch:_)  -> ch
              []      -> b
        in (b', c, a)
      ("color", '=' : val) ->
        let c' = case val of
              "none" -> Nothing
              (ch:_) -> Just ch
              []     -> c
        in (b, c', a)
      ("align", '=' : val) ->
        let a' = map toLower val /= "top"
        in (b, c, a')
      _ -> (b, c, a)

-- | Load all `<id>.txt` ASCII art files from a directory (e.g. `res/pictures`).
loadBuiltinPictureMap :: FilePath -> IO (Map.Map PictureID Craphic)
loadBuiltinPictureMap dir = do
  ex <- doesDirectoryExist dir
  if not ex
    then return Map.empty
    else do
      eFiles <- try (listDirectory dir) :: IO (Either SomeException [FilePath])
      case eFiles of
        Left _ -> return Map.empty
        Right files -> do
          entries <- forM files $ \fn ->
            if ".txt" `isSuffixOf` map toLower fn
              then
                let stem = take (length fn - 4) fn
                in case readMaybe stem :: Maybe Int of
                  Nothing  -> return Nothing
                  Just pid -> do
                    mCrap <- loadPictureFile (dir ++ "/" ++ fn)
                    return $ fmap (\cr -> (PictureID pid, cr)) mCrap
              else return Nothing
          return $ Map.fromList [ kv | Just kv <- entries ]

-- | Load a single `<id>.txt` ASCII art file from a directory on demand.
loadBuiltinPictureById :: FilePath -> Int -> IO (Maybe Craphic)
loadBuiltinPictureById dir pid = loadPictureFile (dir ++ "/" ++ show pid ++ ".txt")

loadPictureFile :: FilePath -> IO (Maybe Craphic)
loadPictureFile fp = do
  ex <- doesFileExist fp
  if not ex
    then return Nothing
    else do
      eBs <- try (BS.readFile fp) :: IO (Either SomeException BS.ByteString)
      return $ case eBs of
        Left _   -> Nothing
        Right bs -> case TE.decodeUtf8' bs of
          Left _   -> Nothing
          Right tx -> Just (parsePictureAaText tx)

-- | Render a 'PictureInf' tree against a preloaded 'Map.Map PictureID Craphic'.
builtinPicFromMap :: Map.Map PictureID Craphic -> PictureInf -> Craphic
builtinPicFromMap mp = go
  where
    go Null              = mempty
    go (Single pid)      = Map.findWithDefault mempty pid mp
    go (Trans dx dy pi') = translate (dx, dy) (go pi')
    go (Xor  p1 p2)      = xor  (go p1) (go p2)
    go (Clip p1 p2)      = clip (go p1) (go p2)
    go (Diff p1 p2)      = diff (go p1) (go p2)
    go (List [])         = mempty
    go (List (p:ps))     = go p <> go (List ps)

-- | Load `res/pictures/*.txt` and return a fast in-memory lookup function.
loadBuiltinPicFn :: FilePath -> IO (PictureInf -> Craphic)
loadBuiltinPicFn dir = builtinPicFromMap <$> loadBuiltinPictureMap dir

-- | Fallback lookup that reads `res/pictures/<id>.txt` on demand (no hardcoded AA in source).
--   For hot rendering loops, prefer 'loadBuiltinPictureMap' / 'loadBuiltinPicFn'.
pic :: PictureInf -> Craphic
pic Null = mempty
pic (Single (PictureID pid)) =
  case unsafePerformIO (loadBuiltinPictureById defaultBuiltinPictureDir pid) of
    Just cr -> cr
    Nothing -> mempty
pic (Trans dx dy pi') = translate (dx, dy) (pic pi')
pic (Xor  p1 p2)      = xor  (pic p1) (pic p2)
pic (Clip p1 p2)      = clip (pic p1) (pic p2)
pic (Diff p1 p2)      = diff (pic p1) (pic p2)
pic (List [])         = mempty
pic (List (pi':pis))  = pic pi' <> pic (List pis)
