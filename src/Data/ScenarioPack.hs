{-# LANGUAGE OverloadedStrings #-}
module Data.ScenarioPack
  ( PackStore(..)
  , defaultPackKey
  , openDirectoryStore
  , openHizpackStore
  , openScenarioStore
  , packDirectoryToHizpack
  , encodeHizpack
  , decodeHizpack
  , encryptBlob
  , decryptBlob
  , xorKeystreamAt
  , normalizeRelPath
  , encodeBase64
  , decodeBase64
  ) where

import PreludeL
import Control.Monad (forM)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AesonT
import Data.Bits (xor, shiftR, shiftL, (.&.), (.|.))
import Data.Char (toLower)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.List (isPrefixOf, isSuffixOf, sort)
import qualified Data.Map as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8, Word64)
import System.Directory
  ( doesDirectoryExist
  , doesFileExist
  , listDirectory
  , renameFile
  , removeFile
  )
import System.IO.Error (tryIOError)
import System.Random (randomIO)

-- ==========================================================================
-- PackStore Abstraction (Plain Directory OR Encrypted .hizpack Archive)
-- ==========================================================================

data PackStore = PackStore
  { packRootName    :: !String
  , packIsEncrypted :: !Bool
  , packReadFile    :: FilePath -> IO (Either String BS.ByteString)
  , packListFiles   :: FilePath -> IO [FilePath]
  }

defaultPackKey :: String
defaultPackKey = "hizardry-pack-v1"

hizpackMagic :: BS.ByteString
hizpackMagic = BS8.pack "HIZPACK1"

normalizeRelPath :: FilePath -> FilePath
normalizeRelPath = dropLeadingSlash . map (\c -> if c == '\\' then '/' else c)
  where
    dropLeadingSlash ('/':xs) = dropLeadingSlash xs
    dropLeadingSlash ('.':'/':xs) = dropLeadingSlash xs
    dropLeadingSlash s = s

-- | Open a plain scenario directory (for authoring / debugging).
openDirectoryStore :: FilePath -> IO (Either String PackStore)
openDirectoryStore dir = do
  isDir <- doesDirectoryExist dir
  if not isDir
    then return $ Left ("Scenario directory not found: " ++ dir)
    else do
      allRel <- collectRelativeFiles dir ""
      let normAll = sort (map normalizeRelPath allRel)
      return $ Right PackStore
        { packRootName    = dir
        , packIsEncrypted = False
        , packReadFile    = \rel -> do
            let full = dir ++ "/" ++ normalizeRelPath rel
            res <- tryIOError (BS.readFile full)
            return $ case res of
              Left  e  -> Left ("Failed to read " ++ rel ++ ": " ++ show e)
              Right bs -> Right bs
        , packListFiles   = \prefix -> do
            let p = normalizeRelPath prefix
            return $ filter (\f -> null p || p `isPrefixOf` f) normAll
        }

-- | Open an encrypted .hizpack scenario file (verifies MAC & decrypts in memory).
openHizpackStore :: String -> FilePath -> IO (Either String PackStore)
openHizpackStore key path = do
  rawRes <- tryIOError (BS.readFile path)
  case rawRes of
    Left  e   -> return $ Left ("Failed to read hizpack file: " ++ show e)
    Right raw -> case decodeHizpack key raw of
      Left  err   -> return $ Left err
      Right files ->
        let normMap = Map.fromList [(normalizeRelPath k, decodeStoredValue v) | (k, v) <- Map.toList files]
            allKeys = sort (Map.keys normMap)
        in return $ Right PackStore
          { packRootName    = path
          , packIsEncrypted = True
          , packReadFile    = \rel ->
              let k = normalizeRelPath rel
              in return $ case Map.lookup k normMap of
                   Just bs -> Right bs
                   Nothing -> Left ("File not found in hizpack: " ++ k)
          , packListFiles   = \prefix -> do
              let p = normalizeRelPath prefix
              return $ filter (\f -> null p || p `isPrefixOf` f) allKeys
          }

-- | Auto-detect directory vs .hizpack file.
openScenarioStore :: String -> FilePath -> IO (Either String PackStore)
openScenarioStore key path = do
  isDir <- doesDirectoryExist path
  if isDir
    then openDirectoryStore path
    else do
      isFile <- doesFileExist path
      if isFile
        then openHizpackStore key path
        else return $ Left ("Scenario path does not exist: " ++ path)

-- ==========================================================================
-- Directory -> Encrypted .hizpack Packager
-- ==========================================================================

-- | Bundle all UTF-8 text/JSON/map files in a directory into an encrypted .hizpack.
packDirectoryToHizpack :: String -> FilePath -> FilePath -> IO (Either String Int)
packDirectoryToHizpack key srcDir dstPath = do
  isDir <- doesDirectoryExist srcDir
  if not isDir
    then return $ Left ("Source directory not found: " ++ srcDir)
    else do
      rels <- collectRelativeFiles srcDir ""
      let validRels = sort [ normalizeRelPath r | r <- rels, isPackableFile r ]
      readRes <- forM validRels $ \r -> do
        let full = srcDir ++ "/" ++ r
        bsRes <- tryIOError (BS.readFile full)
        return $ case bsRes of
          Left  e  -> Left ("Failed to read " ++ full ++ ": " ++ show e)
          Right bs ->
            if isBinaryAssetFile r
              then Right (r, T.pack (b64Prefix ++ encodeBase64 bs))
              else case TE.decodeUtf8' bs of
                Left  _  -> Right (r, T.pack (b64Prefix ++ encodeBase64 bs))
                Right tx -> Right (r, tx)
      case sequence readRes of
        Left  err   -> return $ Left err
        Right pairs -> do
          salt <- randomIO :: IO Word64
          let blob = encodeHizpack key salt (Map.fromList pairs)
              tmp  = dstPath ++ ".tmp"
          BS.writeFile tmp blob
          ren <- tryIOError (renameFile tmp dstPath)
          case ren of
            Right () -> return ()
            Left  _  -> do
              ex <- doesFileExist dstPath
              if ex then removeFile dstPath else return ()
              renameFile tmp dstPath
          return $ Right (length pairs)

isPackableFile :: FilePath -> Bool
isPackableFile f =
  let lf = map toLower f
  in any (`isSuffixOf` lf)
       [ ".json", ".txt", ".map", ".aa", ".md"
       , ".png", ".jpg", ".jpeg", ".webp", ".svg"
       , ".ogg", ".mp3", ".wav"
       ]

isBinaryAssetFile :: FilePath -> Bool
isBinaryAssetFile f =
  let lf = map toLower f
  in any (`isSuffixOf` lf) [".png", ".jpg", ".jpeg", ".webp", ".ogg", ".mp3", ".wav"]

b64Prefix :: String
b64Prefix = "__HIZ_B64__:"

decodeStoredValue :: T.Text -> BS.ByteString
decodeStoredValue tx =
  let s = T.unpack tx
  in if b64Prefix `isPrefixOf` s
       then either (const BS.empty) id (decodeBase64 (drop (length b64Prefix) s))
       else TE.encodeUtf8 tx

b64Alphabet :: String
b64Alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

encodeBase64 :: BS.ByteString -> String
encodeBase64 = go . BS.unpack
  where
    atIdx i = b64Alphabet !! fromIntegral i
    go [] = []
    go [a] =
      let n = fromIntegral a `shiftL` 16 :: Int
      in [ atIdx ((n `shiftR` 18) .&. 63)
         , atIdx ((n `shiftR` 12) .&. 63)
         , '='
         , '='
         ]
    go [a, b] =
      let n = (fromIntegral a `shiftL` 16) .|. (fromIntegral b `shiftL` 8) :: Int
      in [ atIdx ((n `shiftR` 18) .&. 63)
         , atIdx ((n `shiftR` 12) .&. 63)
         , atIdx ((n `shiftR`  6) .&. 63)
         , '='
         ]
    go (a:b:c:rest) =
      let n = (fromIntegral a `shiftL` 16) .|. (fromIntegral b `shiftL` 8) .|. fromIntegral c :: Int
      in atIdx ((n `shiftR` 18) .&. 63)
       : atIdx ((n `shiftR` 12) .&. 63)
       : atIdx ((n `shiftR`  6) .&. 63)
       : atIdx (n .&. 63)
       : go rest

decodeBase64 :: String -> Either String BS.ByteString
decodeBase64 raw = BS.pack <$> go (filter (\c -> c /= '\n' && c /= '\r' && c /= ' ') raw)
  where
    valOf c
      | c >= 'A' && c <= 'Z' = Just (fromEnum c - fromEnum 'A')
      | c >= 'a' && c <= 'z' = Just (fromEnum c - fromEnum 'a' + 26)
      | c >= '0' && c <= '9' = Just (fromEnum c - fromEnum '0' + 52)
      | c == '+'             = Just 62
      | c == '/'             = Just 63
      | otherwise            = Nothing
    go [] = Right []
    go (c1:c2:'=':'=':rest) = case (valOf c1, valOf c2) of
      (Just v1, Just v2) ->
        let n = (v1 `shiftL` 18) .|. (v2 `shiftL` 12)
        in (fromIntegral ((n `shiftR` 16) .&. 0xff) :) <$> go rest
      _ -> Left "Invalid base64 character"
    go (c1:c2:c3:'=':rest) = case (valOf c1, valOf c2, valOf c3) of
      (Just v1, Just v2, Just v3) ->
        let n = (v1 `shiftL` 18) .|. (v2 `shiftL` 12) .|. (v3 `shiftL` 6)
        in (\xs -> fromIntegral ((n `shiftR` 16) .&. 0xff)
                 : fromIntegral ((n `shiftR`  8) .&. 0xff) : xs) <$> go rest
      _ -> Left "Invalid base64 character"
    go (c1:c2:c3:c4:rest) = case (valOf c1, valOf c2, valOf c3, valOf c4) of
      (Just v1, Just v2, Just v3, Just v4) ->
        let n = (v1 `shiftL` 18) .|. (v2 `shiftL` 12) .|. (v3 `shiftL` 6) .|. v4
        in (\xs -> fromIntegral ((n `shiftR` 16) .&. 0xff)
                 : fromIntegral ((n `shiftR`  8) .&. 0xff)
                 : fromIntegral (n .&. 0xff) : xs) <$> go rest
      _ -> Left "Invalid base64 character"
    go _ = Left "Invalid base64 length"

collectRelativeFiles :: FilePath -> FilePath -> IO [FilePath]
collectRelativeFiles root rel = do
  let cur = if null rel then root else root ++ "/" ++ rel
  entries <- filter (not . isPrefixOf ".") <$> listDirectory cur
  nested <- forM entries $ \e -> do
    let nextRel  = if null rel then e else rel ++ "/" ++ e
        nextFull = root ++ "/" ++ nextRel
    isD <- doesDirectoryExist nextFull
    if isD then collectRelativeFiles root nextRel else return [nextRel]
  return (concat nested)

-- ==========================================================================
-- Pure HIZPACK1 Binary Cipher + Integrity MAC (Zero C Dependencies)
-- ==========================================================================

-- | Format: "HIZPACK1" (8B) || salt (8B BE) || mac (8B BE) || encrypted_utf8_json
encodeHizpack :: String -> Word64 -> Map.Map FilePath T.Text -> BS.ByteString
encodeHizpack key salt files =
  let jsonObj = Aeson.object
        [ Key.fromString (normalizeRelPath k) Aeson..= v
        | (k, v) <- Map.toList files
        ]
      plain = LBS.toStrict (Aeson.encode jsonObj)
  in encryptBlob hizpackMagic key salt plain

decodeHizpack :: String -> BS.ByteString -> Either String (Map.Map FilePath T.Text)
decodeHizpack key raw = do
  plain <- decryptBlob hizpackMagic key raw
  val <- Aeson.eitherDecodeStrict plain
  AesonT.parseEither parseFileMap val
  where
    parseFileMap = Aeson.withObject "HizpackFiles" $ \km -> do
      pairs <- forM (KM.toList km) $ \(k, v) -> do
        t <- Aeson.parseJSON v
        pure (normalizeRelPath (Key.toString k), t)
      pure (Map.fromList pairs)

-- | Encrypt an arbitrary payload with an 8-byte magic header, 64-bit random salt,
--   and 64-bit FNV-1a/SplitMix64 integrity MAC:
--   @magic (8B) || salt (8B BE) || mac (8B BE) || xorKeystream(plain)@.
encryptBlob :: BS.ByteString -> String -> Word64 -> BS.ByteString -> BS.ByteString
encryptBlob magic key salt plain =
  let mac = computeMac key salt plain
      ct  = xorKeystream (deriveSeed key salt) plain
  in BS.concat [magic, encodeWord64BE salt, encodeWord64BE mac, ct]

-- | Decrypt and MAC-verify a blob created by 'encryptBlob'.
decryptBlob :: BS.ByteString -> String -> BS.ByteString -> Either String BS.ByteString
decryptBlob magic key raw
  | BS.length raw < BS.length magic + 16 = Left "Invalid encrypted file: too short"
  | BS.take (BS.length magic) raw /= magic = Left "Invalid encrypted file: bad magic header"
  | otherwise =
      let mLen  = BS.length magic
          salt  = decodeWord64BE (BS.take 8 (BS.drop mLen raw))
          mac   = decodeWord64BE (BS.take 8 (BS.drop (mLen + 8) raw))
          ct    = BS.drop (mLen + 16) raw
          plain = xorKeystream (deriveSeed key salt) ct
          expectedMac = computeMac key salt plain
      in if mac /= expectedMac
           then Left "Data integrity check failed (wrong key or corrupted/tampered data)"
           else Right plain

-- | Random-access byte-offset XOR keystream for append-only encrypted streams (e.g. rtsd logs).
--   Symmetric: applying 'xorKeystreamAt key off' twice restores the original bytes.
xorKeystreamAt :: String -> Int -> BS.ByteString -> BS.ByteString
xorKeystreamAt key startOff bs
  | null key || BS.null bs = bs
  | otherwise =
      let baseSeed = deriveSeed key 0x5254534431303031
          n        = BS.length bs
      in BS.pack
           [ BS.index bs i `xor` keyByteAt baseSeed (startOff + i)
           | i <- [0 .. n - 1]
           ]
  where
    keyByteAt :: Word64 -> Int -> Word8
    keyByteAt baseSeed idx =
      let blkIdx = fromIntegral (idx `div` 8) :: Word64
          inBlk  = (idx `mod` 8) * 8
          (w, _) = splitMix64 (baseSeed + blkIdx * 0x9e3779b97f4a7c15)
      in fromIntegral ((w `shiftR` inBlk) .&. 0xff)

-- | SplitMix64 avalanche finalizer
splitMix64 :: Word64 -> (Word64, Word64)
splitMix64 s =
  let s' = s + 0x9e3779b97f4a7c15
      z1 = (s' `xor` (s' `shiftR` 30)) * 0xbf58476d1ce4e5b9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
      z3 = z2 `xor` (z2 `shiftR` 31)
  in (z3, s')

fnv1a64 :: Word64 -> BS.ByteString -> Word64
fnv1a64 initH = BS.foldl' (\h b -> (h `xor` fromIntegral b) * 0x100000001b3) initH

deriveSeed :: String -> Word64 -> Word64
deriveSeed key salt =
  let kBytes = TE.encodeUtf8 (T.pack key)
      h0 = fnv1a64 0xcbf29ce484222325 (encodeWord64BE salt <> kBytes)
      (mixed, _) = splitMix64 h0
  in mixed

computeMac :: String -> Word64 -> BS.ByteString -> Word64
computeMac key salt plain =
  let kBytes = TE.encodeUtf8 (T.pack key)
      h1 = fnv1a64 0x84222325cbf29ce4 (kBytes <> encodeWord64BE salt <> plain <> kBytes)
      (m1, s1) = splitMix64 h1
      (m2, _)  = splitMix64 (s1 `xor` m1)
  in m2

xorKeystream :: Word64 -> BS.ByteString -> BS.ByteString
xorKeystream seed0 bs = BS.pack (go seed0 0 0 (BS.unpack bs))
  where
    go _ _ _ [] = []
    go s buf remBytes (b:rest)
      | remBytes <= 0 =
          let (w, s') = splitMix64 s
              kb = fromIntegral (w .&. 0xff) :: Word8
          in (b `xor` kb) : go s' (w `shiftR` 8) 7 rest
      | otherwise =
          let kb = fromIntegral (buf .&. 0xff) :: Word8
          in (b `xor` kb) : go s (buf `shiftR` 8) (remBytes - 1) rest

encodeWord64BE :: Word64 -> BS.ByteString
encodeWord64BE w = BS.pack
  [ fromIntegral ((w `shiftR` 56) .&. 0xff)
  , fromIntegral ((w `shiftR` 48) .&. 0xff)
  , fromIntegral ((w `shiftR` 40) .&. 0xff)
  , fromIntegral ((w `shiftR` 32) .&. 0xff)
  , fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR`  8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

decodeWord64BE :: BS.ByteString -> Word64
decodeWord64BE bs =
  BS.foldl' (\acc b -> (acc `shiftL` 8) + fromIntegral b) 0 bs
