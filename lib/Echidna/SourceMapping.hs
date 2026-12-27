module Echidna.SourceMapping where

import Control.Applicative ((<|>))
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (IORef, readIORef, atomicModifyIORef')
import Data.List (find, sortBy, sortOn)
import Data.Ord (Down(..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Vector qualified as V
import Data.Word (Word16)

import EVM (initialContract)
import EVM.Dapp (Code(..), DappInfo(..), compareCode, findSrc)
import EVM.Expr (maybeLitByteSimp)
import EVM.Solidity (CodeType(..), SolcContract(..))
import EVM.Types (Contract(..), ContractCode(..), RuntimeCode(..), W256, keccak')

import Echidna.SymExec.Symbolic (forceWord)

-- | Map from contracts' actual codehashes, tagged with the kind of code, to
-- the compile-time codehash of the matching code unit: `runtimeCodehash` for
-- runtime code and `creationCodehash` for creation code. The canonical hash
-- differs from the actual one when immutables are used (runtime) and always
-- for creation code, whose actual hash covers the constructor arguments. The
-- tag keeps an init byte string that happens to equal some runtime byte string
-- from sharing a cache line. `CodehashMap` is used in signature map and
-- coverage map lookups.
type CodehashMap = IORef (Map (CodeType, W256) W256)

-- This is a disposable memo, not campaign state. Constructor arguments and
-- immutables can otherwise leave one entry per deployment for the entire run.
maxCodehashCacheEntries :: Int
maxCodehashCacheEntries = 4096

cacheCodehash :: CodehashMap -> CodeType -> W256 -> W256 -> IO ()
cacheCodehash ref kind actual canonical =
  atomicModifyIORef' ref $ \old ->
    let base = if Map.size old >= maxCodehashCacheEntries then Map.empty else old
    in (Map.insert (kind, actual) canonical base, ())

-- | Which kind of code unit a contract is currently running.
codeTypeOf :: Contract -> CodeType
codeTypeOf contr = case contr.code of
  InitCode _ _ -> Creation
  _ -> Runtime

-- | Lookup a codehash in the `CodehashMap`.
-- In the case that it is not found, find the compile-time codehash and add it to the map.
-- This is done using hevm's `findSrc` function.
lookupCodehash :: CodehashMap -> W256 -> Contract -> DappInfo -> IO W256
lookupCodehash chmap codehash contr dapp
  -- Not kept in the memo: there is no end to the clones, and the memo is
  -- thrown away when it is full.
  | Just clone <- cloneProgram contr = pure (keccak' clone)
  | otherwise = do
      chmapVal <- readIORef chmap
      let kind = codeTypeOf contr
      case Map.lookup (kind, codehash) chmapVal of
        Just val -> pure val
        Nothing -> do
          -- hevm's `findSrc` doesn't always work, since `SolcContract.immutableReferences` isn't always populated
          let program = maybe contr (\code -> initialContract (InitCode code mempty)) (codeProgram contr)
              solcContract = findSrcForReal dapp program
              canonical = case kind of
                Creation -> (.creationCodehash)
                Runtime -> (.runtimeCodehash)
              originalCodehash = maybe (forceWord program.codehash) canonical solcContract
          cacheCodehash chmap kind codehash originalCodehash
          pure originalCodehash

-- | Clones made by ClonesWithImmutableArgs carry their data behind their code,
-- so each has a hash of its own although all clones of one implementation run
-- the same program. This is that program: the code up to the data, with the
-- sizes that depend on the data set to zero. Its hash is the key of all of
-- them. Only this exact layout is a clone, see `findSrcByTemplate`:
--
-- > creation  61 [runtime size] 3d 81 60 0a 3d 39 f3, then the runtime
-- > runtime   3d 3d 3d 3d 36 3d 3d 37 61 [length] 60 37 36 39 36 61 [length] 01 3d
-- >           73 [implementation] 5a f4 3d 3d 93 80 3e 60 35 57 fd 5b f3, then the data
--
-- `clone_program` in `evm2/src/coverage.rs` is the same function.
cloneProgram :: Contract -> Maybe ByteString
cloneProgram contr = case contr.code of
  InitCode bytes _
    | BS.take 1 bytes == "\x61" && BS.take 7 (BS.drop 3 bytes) == "\x3d\x81\x60\x0a\x3d\x39\xf3" ->
        ("\x61\0\0\x3d\x81\x60\x0a\x3d\x39\xf3" <>) <$> runtime (BS.drop 10 bytes)
  RuntimeCode (ConcreteRuntimeCode bytes) -> runtime bytes
  _ -> Nothing
  where
  runtime bytes
    | BS.length bytes >= 55 && and [part `BS.isPrefixOf` BS.drop at bytes | (at, part) <- [(0, start), (11, middle), (19, push), (42, end)]] =
        Just $ BS.concat [start, "\0\0", middle, "\0\0", push, BS.take 20 (BS.drop 22 bytes), end]
    | otherwise = Nothing
  start = "\x3d\x3d\x3d\x3d\x36\x3d\x3d\x37\x61"
  middle = "\x60\x37\x36\x39\x36\x61"
  push = "\x01\x3d\x73"
  end = "\x5a\xf4\x3d\x3d\x93\x80\x3e\x60\x35\x57\xfd\x5b\xf3"

-- | Where the constructor arguments start in a creation code: behind the last
-- metadata of the compiler that has a hash of the sources. Two codes that are
-- the same up to there are the same contract, known to the build or not: the
-- hash covers its sources and settings, and what else can follow is constant
-- data of those sources. Without such metadata nothing tells arguments from code.
-- `constructor_arguments` in `evm2/src/coverage.rs` is the same function.
constructorArguments :: ByteString -> Maybe Int
constructorArguments creation = listToMaybe $ mapMaybe end $ findAllPrefixes creation $
  filter (\prefix -> BS.take 1 prefix == "\xa2") knownBzzrPrefixes
  where
  end (start, prefix) = do
    let metadata = BS.drop start creation
        byte = fmap fromIntegral . BS.indexMaybe metadata
        name = BS.length prefix + fromIntegral (BS.last prefix)
    version <- (\head -> name + 1 + head .&. 0x1f) <$> byte name
    size <- byte version >>= \case
      0x43 -> Just (version + 4)
      0x78 -> (\text -> version + 2 + text) <$> byte (version + 1)
      _ -> Nothing
    high <- byte size
    low <- byte (size + 1)
    if high * 256 + low == size then Just (start + size + 2) else Nothing

-- | The part of a code that tells contracts apart, if that is not all of it:
-- without the data of a clone and without constructor arguments. evm2 has the
-- same function and sends this part, so both engines get one key.
codeProgram :: Contract -> Maybe ByteString
codeProgram contr = cloneProgram contr <|> case contr.code of
  InitCode bytes _ | Just end <- constructorArguments bytes, end < BS.length bytes -> Just (BS.take end bytes)
  _ -> Nothing

-- | Given a map from codehash to some values of type `a`, lookup a contract in the map using its codehash.
-- In current use, the `Map W256 a` will be either a `SignatureMap` or a `CoverageMap`.
-- Returns the compile-time codehash, and the map entry if it is found.
lookupUsingCodehash :: CodehashMap -> Contract -> DappInfo -> Map W256 a -> IO (W256, Maybe a)
lookupUsingCodehash chmap contr dapp mapVal =
  ifNotFound codehash $ do
    codehash' <- lookupCodehash chmap codehash contr dapp
    ifNotFound codehash' $
      pure (codehash', Nothing)
  where
    codehash = forceWord contr.codehash
    ifNotFound key notFoundCase = case Map.lookup key mapVal of
      Nothing -> notFoundCase
      Just val -> pure (key, Just val)

-- | Same as `lookupUsingCodehash`, except we add to the map if we don't find anything.
-- The `make` argument is the IO to generate a new element for the given
-- compile-time codehash; it is only run if nothing is found in the map.
-- In the case that `make` returns `Nothing`, the map will be unchanged.
-- Returns the map entry, if it is found or generated.
lookupUsingCodehashOrInsert :: CodehashMap -> Contract -> DappInfo -> IORef (Map W256 a) -> (W256 -> IO (Maybe a)) -> IO (Maybe a)
lookupUsingCodehashOrInsert chmap contr dapp mapRef make = do
  mapVal <- readIORef mapRef
  (key, valFound) <- lookupUsingCodehash chmap contr dapp mapVal
  case valFound of
    Just val -> pure (Just val)
    Nothing -> applyModification key =<< make key
  where
    applyModification _ Nothing = pure Nothing
    applyModification key (Just val) = atomicModifyIORef' mapRef $ modifyFn key val

    -- Take care of multithreaded edge case
    modifyFn key val oldMap = case Map.lookup key oldMap of
      Just val' -> (oldMap, Just val')
      Nothing -> (Map.insert key val oldMap, Just val)

-- | Try to find a SolcContract with a matching bytecode metadata
findSrcByMetadata :: Contract -> DappInfo -> Maybe SolcContract
findSrcByMetadata contr dapp = find compareMetadata (snd <$> Map.elems dapp.solcByHash) where
  compareMetadata solc = contrMeta == Just (getBytecodeMetadata solc.runtimeCode)
  contrMeta = getBytecodeMetadata <$> contrCode
  contrCode = case contr.code of
    (UnknownCode _) -> Nothing
    (InitCode c _) -> Just c
    (RuntimeCode (ConcreteRuntimeCode c)) -> Just c
    (RuntimeCode (SymbolicRuntimeCode c)) -> Just $ BS.pack $ mapMaybe maybeLitByteSimp $ V.toList c

findSrcForReal :: DappInfo -> Contract -> Maybe SolcContract
findSrcForReal dapp contr =
  findSrc contr dapp <|> findSrcByTemplate contr dapp <|> findSrcByMetadata contr dapp

-- Constructor arguments are data appended to a known creation program.
-- Runtime variants may differ only at compiler-reported immutable locations.
-- Ignore metadata, as hevm's exact-hash lookup already does; it can differ for
-- an archived deployment of otherwise identical code. Never merge unknown code
-- by its opcode layout or by guessing which PUSH operands are immutables.
findSrcByTemplate :: Contract -> DappInfo -> Maybe SolcContract
findSrcByTemplate contr dapp = case contr.code of
  InitCode bytes _ -> find (matchesCreation bytes) creationTemplates
  RuntimeCode (ConcreteRuntimeCode bytes) -> runtimeTemplate bytes
  _ -> Nothing
  where
  creationTemplates = sortOn (Down . BS.length . (.creationCode)) $
    Map.elems dapp.solcByName
  matchesCreation bytes template =
    let program = stripFinalMetadata template.creationCode
        prefix = BS.take (BS.length template.creationCode) bytes
    in not (BS.null program)
       && BS.length bytes >= BS.length template.creationCode
       && stripFinalMetadata prefix == program
  runtimeTemplate bytes = snd <$> find
    (\(Code program refs, _) ->
      compareCode (stripFinalMetadata bytes) (Code (stripFinalMetadata program) refs))
    dapp.solcByCode

-- Embedded contracts can have their own metadata. Only remove a validated
-- final trailer, so executable bytes after an embedded trailer still matter.
stripFinalMetadata :: ByteString -> ByteString
stripFinalMetadata bytes
  | size < 2 = bytes
  | start >= 0 && any (`BS.isPrefixOf` metadata) knownBzzrPrefixes = BS.take start bytes
  | otherwise = bytes
  where
  size = BS.length bytes
  metadataSize = fromIntegral (BS.index bytes (size - 2)) `shiftL` 8
             .|. fromIntegral (BS.index bytes (size - 1))
  start = size - metadataSize - 2
  metadata = BS.drop start bytes

-- | Find the position of CBOR length indicator after a metadata prefix.
-- The length indicator is 2 bytes that encode the distance from prefix start to that position.
-- Returns the position of the length indicator (not including the 2 bytes themselves).
findCBORLength :: ByteString -> Int -> Maybe Int
findCBORLength metadata prefixPos = go (prefixPos + 1)
  where
    go currentPos
      | currentPos + 2 > BS.length metadata = Nothing
      | otherwise = case readWord16BE metadata currentPos of
          Nothing -> Nothing
          Just lengthValue ->
            let distanceFromPrefix = currentPos - prefixPos
            in if fromIntegral lengthValue == distanceFromPrefix
               then Just currentPos
               else go (currentPos + 1)
    -- | Read 2 bytes at given position as big-endian Word16
    readWord16BE :: ByteString -> Int -> Maybe Word16
    readWord16BE bs pos
      | pos + 1 < BS.length bs =
          let b1 = fromIntegral (BS.index bs pos) :: Word16
              b2 = fromIntegral (BS.index bs (pos + 1)) :: Word16
          in Just $ (b1 `shiftL` 8) .|. b2
      | otherwise = Nothing

-- | Find all occurrences of any of the given prefixes in the bytecode,
-- sorted by position descending (from end to start).
findAllPrefixes :: ByteString -> [ByteString] -> [(Int, ByteString)]
findAllPrefixes bs prefixes =
  sortBy (\a b -> compare (Down (fst a)) (Down (fst b))) $ concatMap findAll prefixes
  where
    findAll prefix = go 0
      where
        go offset = case BS.breakSubstring prefix (BS.drop offset bs) of
          (_, rest) | BS.null rest -> []
          (before, _) ->
            let pos = offset + BS.length before
            in (pos, prefix) : go (pos + 1)

getBytecodeMetadata :: ByteString -> ByteString
getBytecodeMetadata bs =
  case firstValid (findAllPrefixes bs knownBzzrPrefixes) of
    Nothing -> bs -- if no valid metadata is found, return the complete bytecode
    Just metadata -> metadata
  where
    firstValid [] = Nothing
    firstValid ((pos, _prefix):rest) =
      case findCBORLength bs pos of
        Just lengthPos ->
          Just $ BS.drop pos (BS.take (lengthPos + 2) bs)
        Nothing -> firstValid rest

knownBzzrPrefixes :: [ByteString]
knownBzzrPrefixes =
  -- a1 65 "bzzr0" 0x58 0x20 (solc <= 0.5.8)
  [ BS.pack [0xa1, 0x65, 98, 122, 122, 114, 48, 0x58, 0x20]
  -- a2 65 "bzzr0" 0x58 0x20 (solc >= 0.5.9)
  , BS.pack [0xa2, 0x65, 98, 122, 122, 114, 48, 0x58, 0x20]
  -- a2 65 "bzzr1" 0x58 0x20 (solc >= 0.5.11)
  , BS.pack [0xa2, 0x65, 98, 122, 122, 114, 49, 0x58, 0x20]
  -- a2 64 "ipfs" 0x58 0x22 (solc >= 0.6.0)
  , BS.pack [0xa2, 0x64, 0x69, 0x70, 0x66, 0x73, 0x58, 0x22]
  ]
