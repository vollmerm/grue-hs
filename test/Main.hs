{-# LANGUAGE OverloadedStrings #-}

-- | Test suite for the grue-hs Z-machine interpreter.
module Main (main) where

import Data.Bits (testBit)
import Data.ByteString qualified as BS
import Data.Foldable (toList)
import Data.List (sort)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (isNothing)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Data.Word (Word16, Word64, Word8)
import Grue.Dictionary
import Grue.Header
import Grue.Instruction
import Grue.Interp
import Grue.Memory
import Grue.Object qualified as Obj
import Grue.VM
import Grue.ZString
import System.Directory (doesFileExist, listDirectory)
import System.FilePath (dropExtension, takeExtension, (</>))
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

main :: IO ()
main = do
  stories <- loadStories
  precise <- loadPrecise
  defaultMain (tests stories precise)

tests :: [Story] -> [Precise] -> TestTree
tests stories precise =
  testGroup
    "grue-hs"
    [ memoryTests
    , headerTests
    , zstringTests
    , dictionaryTests
    , objectTests
    , instructionTests
    , interpTests
    , conformanceTests
    , preciseTests precise
    , storyTests stories
    ]

-- | A bundled story file used for integration tests, with facts the
-- tests check against it.
data StorySpec = StorySpec
  { specPath :: FilePath
  -- ^ Location of the story, relative to the repository.
  , specVersion :: Int
  -- ^ The Z-machine version the story file should report.
  , specKnownObjects :: [T.Text]
  -- ^ Object names that must appear in the object table.
  , specIntro :: [T.Text]
  -- ^ Substrings expected in the output before the first prompt.
  -- Empty also marks stories that open with a yes\/no question
  -- rather than a command prompt, which the save tests skip.
  , specMinWords :: Int
  -- ^ Sanity floor for the dictionary size.
  , specMinObjects :: Int
  -- ^ Sanity floor for the object count.
  }

storySpecs :: [StorySpec]
storySpecs =
  [ StorySpec
      { specPath = "test/stories/cloak.z3"
      , specVersion = 3
      , specKnownObjects = ["Foyer of the Opera House", "small brass hook"]
      , specIntro = ["Cloak of Darkness", "Foyer of the Opera House"]
      , specMinWords = 100
      , specMinObjects = 10
      }
  ]

-- | A story that was loaded.
data Story = Story
  { storyPath :: FilePath
  , storySpec :: StorySpec
  , storyMemory :: Memory
  }

loadStories :: IO [Story]
loadStories = mapM load storySpecs
  where
    load spec = Story (specPath spec) spec . fromStory <$> BS.readFile (specPath spec)

-- | A little memory image with recognizable contents: byte @i@ holds
-- value @i@ for the first 256 bytes.
countingMemory :: Memory
countingMemory = fromStory (BS.pack [0 .. 255])

memoryTests :: TestTree
memoryTests =
  testGroup
    "Grue.Memory"
    [ testCase "memorySize matches story length" $
        memorySize countingMemory @?= 256
    , testCase "peekByte reads story bytes" $ do
        peekByte countingMemory 0 @?= 0
        peekByte countingMemory 17 @?= 17
        peekByte countingMemory 255 @?= 255
    , testCase "peekWord is big-endian" $
        peekWord countingMemory 1 @?= 0x0102
    , testCase "pokeByte overlays the story" $ do
        let mem = pokeByte 10 0xab countingMemory
        peekByte mem 10 @?= 0xab
        peekByte mem 9 @?= 9
        peekByte mem 11 @?= 11
    , testCase "pokeWord stores big-endian" $ do
        let mem = pokeWord 4 0xbeef countingMemory
        peekByte mem 4 @?= 0xbe
        peekByte mem 5 @?= 0xef
    , testCase "originalBytes ignores writes" $ do
        let mem = pokeWord 0 0xffff countingMemory
        originalBytes mem @?= BS.pack [0 .. 255]
    , testProperty "peekWord after pokeWord round-trips" $
        \(w :: Word) ->
          forAll (choose (0, 254)) $ \addr ->
            let value = fromIntegral w
                mem = pokeWord addr value countingMemory
             in peekWord mem addr === value
    , testProperty "peekByte after pokeByte round-trips" $
        \(w :: Word) ->
          forAll (choose (0, 255)) $ \addr ->
            let value = fromIntegral w
                mem = pokeByte addr value countingMemory
             in peekByte mem addr === value
    ]

-- | Build a synthetic version 3 story: a zeroed 64-byte header with
-- the given word fields poked in, followed by a payload starting at
-- address 64.
mkStory :: [(Int, Word16)] -> [Word8] -> Memory
mkStory = mkStoryVersion 3

-- | Build a story of a given version from header field overrides and a
-- payload placed just after the 64-byte header.
mkStoryVersion :: Word8 -> [(Int, Word16)] -> [Word8] -> Memory
mkStoryVersion version fields payload = foldr (uncurry pokeWord) versioned fields
  where
    versioned = pokeByte 0 version blank
    blank = fromStory (BS.pack (replicate 64 0 ++ payload))

-- | The synthetic story used by the header tests, with distinctive
-- values in every field read by 'readHeader'.
syntheticStory :: Memory
syntheticStory =
  placeBytes 0x12 (zsciiBytes "871221")
    . mkStory
      [ (0x02, 0x0039) -- release
      , (0x04, 0x4224) -- high memory base
      , (0x06, 0x4321) -- initial program counter
      , (0x08, 0x1234) -- dictionary
      , (0x0a, 0x0876) -- object table
      , (0x0c, 0x0102) -- globals
      , (0x0e, 0x0442) -- static memory base
      , (0x18, 0x0040) -- abbreviations
      , (0x2e, 0x0456) -- terminating characters
      , (0x34, 0x0789) -- alphabet table
      , (0x36, 0x09ab) -- header extension table
      , (0x1a, 40) -- file length, stored divided by 2 in version 3
      , (0x1c, 0xbeef) -- checksum
      ]
    $ replicate 16 3

-- | Split a 16-bit word into big-endian bytes.
wordBytes :: Word16 -> [Word8]
wordBytes w = [fromIntegral (w `div` 256), fromIntegral (w `mod` 256)]

placeBytes :: Int -> [Word8] -> Memory -> Memory
placeBytes addr bytes mem =
  foldr (\(i, b) -> pokeByte i b) mem (zip [addr ..] bytes)

zsciiBytes :: String -> [Word8]
zsciiBytes = map encode
  where
    encode '\n' = 13
    encode c = fromIntegral (fromEnum c)

headerTests :: TestTree
headerTests =
  testGroup
    "Grue.Header"
    [ testCase "reads fields of a synthetic story" $ do
        let hdr = readHeader syntheticStory
        zVersion hdr @?= 3
        release hdr @?= 57
        serial hdr @?= "871221"
        highMemBase hdr @?= 0x4224
        initialPC hdr @?= 0x4321
        dictionaryAddr hdr @?= 0x1234
        objectTableAddr hdr @?= 0x0876
        globalsAddr hdr @?= 0x0102
        staticBase hdr @?= 0x0442
        abbreviationsAddr hdr @?= 0x0040
        terminatingCharsAddr hdr @?= 0x0456
        alphabetTableAddr hdr @?= 0x0789
        headerExtTableAddr hdr @?= 0x09ab
        fileLength hdr @?= 80
        checksum hdr @?= 0xbeef
    , testCase "packed addresses double in version 3" $ do
        let hdr = readHeader syntheticStory
        packedToByte hdr 0x2000 @?= 0x4000
    , testCase "computeChecksum sums bytes past the header" $ do
        let hdr = readHeader syntheticStory
        -- 16 payload bytes of value 3 each; declared length 80 caps the
        -- region at end of file.
        computeChecksum syntheticStory hdr @?= 48
    ]

-- | A story whose payload is the given Z-string words, placed at
-- address 64, with the abbreviations table also rooted there.
zstringStory :: [Word16] -> Memory
zstringStory = mkStory [(0x18, 64)] . concatMap wordBytes

-- | Decode the Z-string at address 64 of a story built from the given
-- words.
decodeWords :: [Word16] -> T.Text
decodeWords ws = decodeStringAt mem (readHeader mem) 64
  where
    mem = zstringStory ws

zstringTests :: TestTree
zstringTests =
  testGroup
    "Grue.ZString"
    [ testCase "decodes plain lower-case text" $
        -- "hello" is [13,10,17] [17,20,pad] with the end bit set.
        decodeWords [0x3551, 0xc685] @?= "hello"
    , testCase "returns the address past the end word" $ do
        let mem = zstringStory [0x3551, 0xc685]
        snd (decodeString mem (readHeader mem) 64) @?= 68
    , testCase "shifts select upper case and punctuation" $
        -- "Hi." is [4,13,14] [5,18,pad].
        decodeWords [0x11ae, 0x9645] @?= "Hi."
    , testCase "A2 character 7 is a new-line" $
        decodeWords [0x94e5] @?= "\n"
    , testCase "ZSCII escapes decode arbitrary characters" $
        -- "@" is code 64: [5,6,2] [0? no: continuation] — z-chars
        -- [5,6,2,0,5,5], where 2 and 0 are the halves of the code.
        decodeWords [0x14c2, 0x80a5] @?= "@"
    , testCase "abbreviations expand from the table" $ do
        -- Payload: entry 0 of the abbreviations table points at the
        -- "hello" string stored at byte 72 (word address 36), and the
        -- string at 66 is [1,0,pad]: abbreviation 0.
        let mem =
              mkStory [(0x18, 64)] . concat $
                [ wordBytes 36
                , concatMap wordBytes [0x8405]
                , [0, 0, 0, 0]
                , concatMap wordBytes [0x3551, 0xc685]
                ]
        decodeStringAt mem (readHeader mem) 66 @?= "hello"
    , testCase "the default Unicode table has 69 entries" $ do
        zsciiToChar 155 @?= Just 'ä'
        zsciiToChar 161 @?= Just 'ß'
        zsciiToChar 223 @?= Just '¿'
        zsciiToChar 224 @?= Nothing
    , testCase "version 5 custom alphabet tables round-trip story text" $ do
        let base =
              mkStoryVersion 5 [(0x34, 0x80)] (replicate 256 0)
            alphabetTable =
              concatMap
                zsciiBytes
                [ "@bcdefghijklmnopqrstuvwxyz"
                , "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
                , " \n0123456789.,!?_#'\"/\\-:()"
                ]
            mem0 = placeBytes 0x80 alphabetTable base
            hdr = readHeader mem0
            encoded = encodeWordInStory mem0 hdr "@"
            mem = placeBytes 0x100 (concatMap wordBytes encoded) mem0
        decodeStringAt mem hdr 0x100 @?= "@"
    , testCase "version 5 custom Unicode tables map extra ZSCII codes" $ do
        let mem =
              foldr
                (uncurry placeBytes)
                (mkStoryVersion 5 [(0x36, 0x90)] (replicate 256 0))
                [ (0x90, wordBytes 3 ++ wordBytes 0 ++ wordBytes 0 ++ wordBytes 0xa0)
                , (0xa0, 1 : wordBytes 0x03a9)
                ]
            hdr = readHeader mem
        zsciiToCharInStory mem hdr 155 @?= Just '\x03A9'
        charToZsciiInStory mem hdr '\x03A9' @?= Just 155
    , testCase "Beyond Zork's IBM PC graphics codes become box-drawing characters" $ do
        let beyondZork = placeBytes 0x12 (zsciiBytes "871221") (mkStoryVersion 5 [(0x02, 57)] [])
            otherStory = mkStoryVersion 5 [(0x02, 1)] []
            chars mem = map (zsciiToCharInStory mem (readHeader mem)) [24, 179, 196, 218, 219]
        chars beyondZork @?= map Just "↑│─┌£"
        chars otherStory @?= [Nothing, Just 'Ú', Just 'Â', Just 'Ð', Just '£']
    , testCase "encodeWord matches the standard's worked example" $ do
        let v4Header = (readHeader syntheticStory) {zVersion = 4}
        encodeWord v4Header "i" @?= [0x38a5, 0x14a5, 0x94a5]
    , testCase "encodeWord truncates to six Z-characters in version 3" $
        encodeWord (readHeader syntheticStory) "abcdefgh"
          @?= [0x18e8, 0xa54b]
    , testCase "encodeWord lower-cases its input" $ do
        let hdr = readHeader syntheticStory
        encodeWord hdr "Sword" @?= encodeWord hdr "sword"
    , testProperty "decode of encodeWord round-trips short words" $
        forAll (resize 6 (listOf1 (choose ('a', 'z')))) $ \letters ->
          let word = T.pack (take 6 letters)
           in decodeWords (encodeWord (readHeader syntheticStory) word)
                === word
    , testCase "punctuation survives the dictionary encoding" $
        decodeWords (encodeWord (readHeader syntheticStory) "x-ray")
          @?= "x-ray"
    ]

-- | A story holding a small dictionary at address 64: separators
-- @. , \"@, entry length 7, and four sorted words.
dictStory :: Memory
dictStory = mkStory [(0x08, 64)] payload
  where
    v3hdr = readHeader (mkStory [] [])
    entry w = concatMap wordBytes (encodeWord v3hdr w) ++ [0, 0, 0]
    payload =
      [3, 46, 44, 34, 7, 0, 4]
        ++ concatMap entry ["go", "look", "nearby", "sword"]

dictionaryTests :: TestTree
dictionaryTests =
  testGroup
    "Grue.Dictionary"
    [ testCase "reads the dictionary header" $ do
        let dict = readDictionary dictStory (readHeader dictStory)
        dictSeparators dict @?= ".,\""
        dictEntryLength dict @?= 7
        dictEntryCount dict @?= 4
        dictEntriesAddr dict @?= 71
    , testCase "finds every word at its entry address" $ do
        let hdr = readHeader dictStory
            dict = readDictionary dictStory hdr
        lookupWord dictStory hdr dict "go" @?= Just 71
        lookupWord dictStory hdr dict "look" @?= Just 78
        lookupWord dictStory hdr dict "nearby" @?= Just 85
        lookupWord dictStory hdr dict "sword" @?= Just 92
    , testCase "misses absent words" $ do
        let hdr = readHeader dictStory
            dict = readDictionary dictStory hdr
        lookupWord dictStory hdr dict "xyzzy" @?= Nothing
    , testCase "long words match by their truncation" $ do
        let hdr = readHeader dictStory
            dict = readDictionary dictStory hdr
        lookupWord dictStory hdr dict "nearbyish" @?= Just 85
    , testCase "tokenize follows the standard's example" $ do
        let dict = readDictionary dictStory (readHeader dictStory)
        tokenize dict "fred,go  fishing"
          @?= [(0, "fred"), (4, ","), (5, "go"), (9, "fishing")]
    , testCase "tokenize of empty input is empty" $ do
        let dict = readDictionary dictStory (readHeader dictStory)
        tokenize dict "   " @?= []
    , testCase "version 5 dictionary separators use the story Unicode table" $ do
        let dict =
              [1, 155, 9, 0, 1]
                ++ concatMap wordBytes (encodeWord (readHeader (mkStoryVersion 5 [] [])) "go")
                ++ [0, 0, 0]
            mem =
              foldr
                (uncurry placeBytes)
                (mkStoryVersion 5 [(0x08, 64), (0x36, 0x90)] (replicate 256 0))
                [ (64, dict)
                , (0x90, wordBytes 3 ++ wordBytes 0 ++ wordBytes 0 ++ wordBytes 0xa0)
                , (0xa0, 1 : wordBytes 0x03a9)
                ]
            hdr = readHeader mem
            input = T.pack ['g', 'o', '\x03A9', 'e', 'a', 's', 't']
        tokenize (readDictionary mem hdr) input
          @?= [(0, "go"), (2, "\x03A9"), (3, "east")]
    ]

-- | A story with a three-object tree at address 64: object 1 ("box")
-- has children 2 and 3.  Object 1 provides properties 18 (word) and
-- 4 (byte); the defaults table gives property 5 the value 0xab.
objStory :: Memory
objStory = mkStory [(0x0a, 64), (72, 0x00ab)] payload
  where
    defaults = replicate 62 0
    entry (par, sib, chi, props) =
      [0, 0, 0, 0, par, sib, chi] ++ wordBytes props
    entries =
      concatMap
        entry
        [ (0, 0, 2, 153) -- object 1
        , (1, 3, 0, 162) -- object 2
        , (1, 0, 0, 167) -- object 3
        ]
    propTable1 =
      [1, 0x9e, 0x9d] -- short name "box" in one word
        ++ [50, 0xca, 0xfe] -- property 18, two bytes
        ++ [4, 7] -- property 4, one byte
        ++ [0]
    propTable2 = [0] ++ [36, 0x12, 0x34] ++ [0]
    propTable3 = [0, 0]
    payload = defaults ++ entries ++ propTable1 ++ propTable2 ++ propTable3

objectTests :: TestTree
objectTests =
  testGroup
    "Grue.Object"
    [ testCase "reads tree links" $ do
        let hdr = readHeader objStory
        Obj.parent objStory hdr 2 @?= 1
        Obj.sibling objStory hdr 2 @?= 3
        Obj.child objStory hdr 1 @?= 2
        Obj.parent objStory hdr 1 @?= 0
    , testCase "attributes set, test, and clear" $ do
        let hdr = readHeader objStory
        Obj.testAttr objStory hdr 1 0 @?= False
        let mem1 = Obj.setAttr hdr 1 0 objStory
        Obj.testAttr mem1 hdr 1 0 @?= True
        peekByte mem1 (64 + 62) @?= 0x80
        let mem2 = Obj.setAttr hdr 1 31 mem1
        Obj.testAttr mem2 hdr 1 31 @?= True
        peekByte mem2 (64 + 62 + 3) @?= 0x01
        let mem3 = Obj.clearAttr hdr 1 0 mem2
        Obj.testAttr mem3 hdr 1 0 @?= False
        Obj.testAttr mem3 hdr 1 31 @?= True
    , testCase "reads short names" $ do
        let hdr = readHeader objStory
        Obj.shortName objStory hdr 1 @?= "box"
        Obj.shortName objStory hdr 2 @?= ""
    , testCase "property values, defaults, and writes" $ do
        let hdr = readHeader objStory
        Obj.propertyValue objStory hdr 1 18 @?= 0xcafe
        Obj.propertyValue objStory hdr 1 4 @?= 7
        Obj.propertyValue objStory hdr 1 5 @?= 0x00ab
        Obj.propertyValue objStory hdr 1 1 @?= 0
        let mem = Obj.putProperty hdr 1 4 0xff12 objStory
        Obj.propertyValue mem hdr 1 4 @?= 0x12
        let mem2 = Obj.putProperty hdr 1 18 0x5555 objStory
        Obj.propertyValue mem2 hdr 1 18 @?= 0x5555
    , testCase "property addresses and lengths" $ do
        let hdr = readHeader objStory
        Obj.propertyAddr objStory hdr 1 18 @?= 157
        Obj.propertyAddr objStory hdr 1 4 @?= 160
        Obj.propertyAddr objStory hdr 1 5 @?= 0
        Obj.propertyLen objStory hdr 157 @?= 2
        Obj.propertyLen objStory hdr 160 @?= 1
        Obj.propertyLen objStory hdr 0 @?= 0
    , testCase "walks the property list in order" $ do
        let hdr = readHeader objStory
        Obj.nextProperty objStory hdr 1 0 @?= 18
        Obj.nextProperty objStory hdr 1 18 @?= 4
        Obj.nextProperty objStory hdr 1 4 @?= 0
        Obj.nextProperty objStory hdr 3 0 @?= 0
    , testCase "removeObject unlinks a first child" $ do
        let hdr = readHeader objStory
            mem = Obj.removeObject hdr 2 objStory
        Obj.child mem hdr 1 @?= 3
        Obj.parent mem hdr 2 @?= 0
        Obj.sibling mem hdr 2 @?= 0
    , testCase "removeObject unlinks a later sibling" $ do
        let hdr = readHeader objStory
            mem = Obj.removeObject hdr 3 objStory
        Obj.child mem hdr 1 @?= 2
        Obj.sibling mem hdr 2 @?= 0
        Obj.parent mem hdr 3 @?= 0
    , testCase "insertObject makes the first child" $ do
        let hdr = readHeader objStory
            mem = Obj.insertObject hdr 3 2 objStory
        Obj.child mem hdr 2 @?= 3
        Obj.parent mem hdr 3 @?= 2
        Obj.sibling mem hdr 3 @?= 0
        Obj.child mem hdr 1 @?= 2
        Obj.sibling mem hdr 2 @?= 0
    , testCase "counts the objects" $
        Obj.objectCount objStory (readHeader objStory) @?= 3
    , testGroup "version 4 layout" objectV4Cases
    ]

-- | A version 4 story with the same three-object tree as 'objStory',
-- exercising the wider v4 layout: 14-byte entries with word-sized links
-- and 48 attributes, a 63-word defaults table, and the one- and
-- two-byte property size encodings.  Object 1 provides properties 20
-- (three bytes, stored with two size bytes), 18 (a word) and 4 (a
-- byte); the defaults table gives property 5 the value 0xab.
objStoryV4 :: Memory
objStoryV4 = mkStoryVersion 4 [(0x0a, 64), (72, 0x00ab)] payload
  where
    defaults = replicate 126 0
    entry (par, sib, chi, props) =
      replicate 6 0 ++ concatMap wordBytes [par, sib, chi, props]
    entries =
      concatMap
        entry
        [ (0, 0, 2, 232) -- object 1
        , (1, 3, 0, 246) -- object 2
        , (1, 0, 0, 248) -- object 3
        ]
    propTable1 =
      [1, 0x9e, 0x9d] -- short name "box"
        ++ [0x94, 0xc3, 0x11, 0x22, 0x33] -- property 20, three bytes (two size bytes)
        ++ [0x52, 0xca, 0xfe] -- property 18, a word
        ++ [4, 7] -- property 4, a byte
        ++ [0]
    propTable2 = [0, 0]
    propTable3 = [0, 0]
    payload = defaults ++ entries ++ propTable1 ++ propTable2 ++ propTable3

objectV4Cases :: [TestTree]
objectV4Cases =
  [ testCase "reads word-sized tree links" $ do
      let hdr = readHeader objStoryV4
      Obj.parent objStoryV4 hdr 2 @?= 1
      Obj.sibling objStoryV4 hdr 2 @?= 3
      Obj.child objStoryV4 hdr 1 @?= 2
      Obj.parent objStoryV4 hdr 1 @?= 0
  , testCase "attributes span 48 flags" $ do
      let hdr = readHeader objStoryV4
      Obj.testAttr objStoryV4 hdr 1 47 @?= False
      let mem1 = Obj.setAttr hdr 1 47 objStoryV4
      Obj.testAttr mem1 hdr 1 47 @?= True
      peekByte mem1 (64 + 126 + 5) @?= 0x01
      let mem2 = Obj.setAttr hdr 1 0 mem1
      peekByte mem2 (64 + 126) @?= 0x80
  , testCase "reads short names" $ do
      let hdr = readHeader objStoryV4
      Obj.shortName objStoryV4 hdr 1 @?= "box"
      Obj.shortName objStoryV4 hdr 2 @?= ""
  , testCase "property values across both size encodings" $ do
      let hdr = readHeader objStoryV4
      Obj.propertyValue objStoryV4 hdr 1 20 @?= 0x1122
      Obj.propertyValue objStoryV4 hdr 1 18 @?= 0xcafe
      Obj.propertyValue objStoryV4 hdr 1 4 @?= 7
      Obj.propertyValue objStoryV4 hdr 1 5 @?= 0x00ab
      Obj.propertyValue objStoryV4 hdr 1 1 @?= 0
  , testCase "property addresses and lengths" $ do
      let hdr = readHeader objStoryV4
      Obj.propertyAddr objStoryV4 hdr 1 20 @?= 237
      Obj.propertyAddr objStoryV4 hdr 1 18 @?= 241
      Obj.propertyAddr objStoryV4 hdr 1 4 @?= 244
      Obj.propertyLen objStoryV4 hdr 237 @?= 3
      Obj.propertyLen objStoryV4 hdr 241 @?= 2
      Obj.propertyLen objStoryV4 hdr 244 @?= 1
  , testCase "walks the property list in descending order" $ do
      let hdr = readHeader objStoryV4
      Obj.nextProperty objStoryV4 hdr 1 0 @?= 20
      Obj.nextProperty objStoryV4 hdr 1 20 @?= 18
      Obj.nextProperty objStoryV4 hdr 1 18 @?= 4
      Obj.nextProperty objStoryV4 hdr 1 4 @?= 0
  , testCase "counts the objects" $
      Obj.objectCount objStoryV4 (readHeader objStoryV4) @?= 3
  ]

-- | Decode the instruction assembled from the given bytes, placed at
-- address 64 of an otherwise empty story.
decodeAt :: [Word8] -> (Instruction, Int)
decodeAt = decodeAtVersion 3

-- | Decode an instruction in a story of the given version.
decodeAtVersion :: Word8 -> [Word8] -> (Instruction, Int)
decodeAtVersion version bytes = decode mem (readHeader mem) 64
  where
    mem = mkStoryVersion version [] bytes

instructionTests :: TestTree
instructionTests =
  testGroup
    "Grue.Instruction"
    [ testCase "long form with variable and small constant" $
        decodeAt [0x54, 0x10, 0x05, 0x00]
          @?= ( Instruction Add [ByVariable 16, SmallConst 5] (Just 0) Nothing Nothing
              , 68
              )
    , testCase "short form 1OP with a large constant and short branch" $
        decodeAt [0x80, 0x12, 0x34, 0xc5]
          @?= ( Instruction
                  Jz
                  [LargeConst 0x1234]
                  Nothing
                  (Just (Branch True 67 (BranchAddr 71)))
                  Nothing
              , 68
              )
    , testCase "branch offset 0 means return false" $
        decodeAt [0x90, 0x05, 0x40]
          @?= ( Instruction
                  Jz
                  [SmallConst 5]
                  Nothing
                  (Just (Branch False 66 BranchReturnFalse))
                  Nothing
              , 67
              )
    , testCase "long branches are 14-bit signed" $
        decodeAt [0x01, 0x01, 0x02, 0x3f, 0xff]
          @?= ( Instruction
                  Je
                  [SmallConst 1, SmallConst 2]
                  Nothing
                  (Just (Branch False 67 (BranchAddr 66)))
                  Nothing
              , 69
              )
    , testCase "variable form VAR with type byte" $
        decodeAt [0xe0, 0x2f, 0x12, 0x34, 0x07, 0x01]
          @?= ( Instruction
                  Call
                  [LargeConst 0x1234, ByVariable 7]
                  (Just 1)
                  Nothing
                  Nothing
              , 70
              )
    , testCase "variable form 2OP can carry three operands" $
        decodeAt [0xc1, 0x57, 1, 2, 3, 0xc5]
          @?= ( Instruction
                  Je
                  [SmallConst 1, SmallConst 2, SmallConst 3]
                  Nothing
                  (Just (Branch True 69 (BranchAddr 73)))
                  Nothing
              , 70
              )
    , testCase "print carries its inline text" $
        decodeAt [0xb2, 0x35, 0x51, 0xc6, 0x85]
          @?= ( Instruction Print [] Nothing Nothing (Just "hello")
              , 69
              )
    , testCase "get_child both stores and branches" $
        decodeAt [0xa2, 0x05, 0x00, 0x46]
          @?= ( Instruction
                  GetChild
                  [ByVariable 5]
                  (Just 0)
                  (Just (Branch False 67 (BranchAddr 72)))
                  Nothing
              , 68
              )
    , testGroup "version 4 opcodes" instructionV4Cases
    ]

instructionV4Cases :: [TestTree]
instructionV4Cases =
  [ testCase "call_1s stores its result" $
      decodeAtVersion 4 [0x98, 0x12, 0x03]
        @?= (Instruction Call1s [SmallConst 0x12] (Just 3) Nothing Nothing, 67)
  , testCase "call_2s stores its result" $
      decodeAtVersion 4 [0x19, 0x0a, 0x0b, 0x04]
        @?= ( Instruction
                Call2s
                [SmallConst 0x0a, SmallConst 0x0b]
                (Just 4)
                Nothing
                Nothing
            , 68
            )
  , testCase "call_vs2 reads two type bytes for up to eight operands" $
      decodeAtVersion 4 [0xec, 0x55, 0x7f, 1, 2, 3, 4, 5, 0x06]
        @?= ( Instruction
                CallVs2
                (map SmallConst [1, 2, 3, 4, 5])
                (Just 6)
                Nothing
                Nothing
            , 73
            )
  , testCase "scan_table both stores and branches" $
      decodeAtVersion 4 [0xf7, 0x57, 0x05, 0x40, 0x03, 0x07, 0xc5]
        @?= ( Instruction
                ScanTable
                [SmallConst 5, SmallConst 0x40, SmallConst 3]
                (Just 7)
                (Just (Branch True 70 (BranchAddr 74)))
                Nothing
            , 71
            )
  , testGroup "version 5 opcodes" instructionV5Cases
  ]

instructionV5Cases :: [TestTree]
instructionV5Cases =
  [ testCase "call_1n discards its result" $
      decodeAtVersion 5 [0x9f, 0x12]
        @?= (Instruction Call1n [SmallConst 0x12] Nothing Nothing Nothing, 66)
  , testCase "call_2n discards its result" $
      decodeAtVersion 5 [0x1a, 0x0a, 0x0b]
        @?= ( Instruction
                Call2n
                [SmallConst 0x0a, SmallConst 0x0b]
                Nothing
                Nothing
                Nothing
            , 67
            )
  , testCase "version 5 not uses the variable form" $
      decodeAtVersion 5 [0xf8, 0x7f, 0x12, 0x03]
        @?= (Instruction Not [SmallConst 0x12] (Just 3) Nothing Nothing, 68)
  , testCase "call_vn discards its result" $
      decodeAtVersion 5 [0xf9, 0x5f, 1, 2]
        @?= ( Instruction
                CallVn
                [SmallConst 1, SmallConst 2]
                Nothing
                Nothing
                Nothing
            , 68
            )
  , testCase "call_vn2 reads two type bytes and discards its result" $
      decodeAtVersion 5 [0xfa, 0x55, 0x7f, 1, 2, 3, 4, 5]
        @?= ( Instruction
                CallVn2
                (map SmallConst [1, 2, 3, 4, 5])
                Nothing
                Nothing
                Nothing
            , 72
            )
  , testCase "extended form decodes set_font" $
      decodeAtVersion 5 [0xbe, 0x04, 0x7f, 0x04, 0x00]
        @?= ( Instruction SetFont [SmallConst 4] (Just 0) Nothing Nothing
            , 69
            )
  , testCase "extended form decodes art_shift" $
      decodeAtVersion 5 [0xbe, 0x03, 0x5f, 0x10, 0x02, 0x07]
        @?= ( Instruction
                ArtShift
                [SmallConst 0x10, SmallConst 0x02]
                (Just 7)
                Nothing
                Nothing
            , 70
            )
  , testCase "version 5 aread stores its terminator result" $
      decodeAtVersion 5 [0xe4, 0x0f, 0x01, 0x80, 0x01, 0xc0, 0x10]
        @?= ( Instruction
                Sread
                [LargeConst 0x0180, LargeConst 0x01c0]
                (Just 0x10)
                Nothing
                Nothing
            , 71
            )
  , testCase "tokenise decodes four operands" $
      decodeAtVersion 5 [0xfb, 0x05, 0x01, 0x80, 0x01, 0xc0, 0x00, 0x01]
        @?= ( Instruction
                Tokenise
                [LargeConst 0x0180, LargeConst 0x01c0, SmallConst 0x00, SmallConst 0x01]
                Nothing
                Nothing
                Nothing
            , 72
            )
  , testCase "version 5 save stores instead of branching" $
      decodeAtVersion 5 [0xb5, 0x10]
        @?= (Instruction Save [] (Just 0x10) Nothing Nothing, 66)
  , testCase "version 5 restore stores instead of branching" $
      decodeAtVersion 5 [0xb6, 0x10]
        @?= (Instruction Restore [] (Just 0x10) Nothing Nothing, 66)
  , testCase "version 5 catch stores the current stack frame" $
      decodeAtVersion 5 [0xb9, 0x10]
        @?= (Instruction Catch [] (Just 0x10) Nothing Nothing, 66)
  , testCase "version 5 throw decodes as a 2OP instruction" $
      decodeAtVersion 5 [0x3c, 42, 0x10]
        @?= ( Instruction
                Throw
                [SmallConst 42, ByVariable 16]
                Nothing
                Nothing
                Nothing
            , 67
            )
  , testCase "version 5 piracy branches like a 0OP test" $
      decodeAtVersion 5 [0xbf, 0xc4]
        @?= ( Instruction
                Piracy
                []
                Nothing
                (Just (Branch True 65 (BranchAddr 68)))
                Nothing
            , 66
            )
  ]

-- | Boot a story assembled from segments of bytes at absolute
-- addresses.  The header points the program counter at 64, the
-- dictionary at 0x100, and the globals at 0x130.
bootProg :: [(Int, [Word8])] -> VM
bootProg = bootProgVersion 3

-- | Like 'bootProg', but for a story of the given version.
bootProgVersion :: Word8 -> [(Int, [Word8])] -> VM
bootProgVersion version = boot . progImage version

-- | Like 'bootProg', but with an explicit random seed.
bootProgSeeded :: Word64 -> [(Int, [Word8])] -> VM
bootProgSeeded seed = bootWithSeed seed . progImage 3

runProgVersion :: Word8 -> [Word8] -> (T.Text, Stop)
runProgVersion version code = (out, stop)
  where
    (out, stop, _) = runProgVMVersion version code

runProgVMVersion :: Word8 -> [Word8] -> (T.Text, Stop, VM)
runProgVMVersion version code = run (bootProgVersion version [(64, code)])

-- | The flattened story image for a set of code segments.
progImage :: Word8 -> [(Int, [Word8])] -> BS.ByteString
progImage version segments = storyBytes mem
  where
    mem0 =
      mkStoryVersion version [(0x06, 64), (0x08, 0x100), (0x0c, 0x130)] (replicate 448 0)
    place (addr, bytes) m =
      foldr (\(i, b) -> pokeByte i b) m (zip [addr ..] bytes)
    mem = foldr place mem0 segments

-- | The flattened image of a story's current memory.
storyBytes :: Memory -> BS.ByteString
storyBytes mem = BS.pack [peekByte mem i | i <- [0 .. memorySize mem - 1]]

-- | Run a program consisting of a single code segment at address 64.
runProg :: [Word8] -> (T.Text, Stop)
runProg code = (out, stop)
  where
    (out, stop, _) = runProgVM code

-- | Like 'runProg', but also expose the final machine state.
runProgVM :: [Word8] -> (T.Text, Stop, VM)
runProgVM code = run (bootProg [(64, code)])

-- | A small dictionary for programs that read input: separators
-- @. , \"@, entry length 7, and four sorted words.
dictBytes :: [Word8]
dictBytes = dictBytesVersion 3

dictBytesVersion :: Word8 -> [Word8]
dictBytesVersion version =
  [3, 46, 44, 34, fromIntegral (2 * length (encodeWord hdr "go") + 3), 0, 4]
    ++ concatMap entry ["go", "look", "nearby", "sword"]
  where
    hdr = readHeader (mkStoryVersion version [] [])
    entry w = concatMap wordBytes (encodeWord hdr w) ++ [0, 0, 0]

interpTests :: TestTree
interpTests =
  testGroup
    "Grue.Interp"
    [ testCase "adds and prints" $
        runProg [0x14, 3, 4, 0x00, 0xe6, 0xbf, 0x00, 0xba]
          @?= ("7", Halted)
    , testCase "calls a routine with default locals" $ do
        let main' = [0xe0, 0x3f, 0x00, 0x25, 0x10, 0xe6, 0xbf, 0x10, 0xba]
            routine = [0x01, 0x00, 0x05, 0xab, 0x01]
            (out, stop, _) = run (bootProg [(64, main'), (74, routine)])
        (out, stop) @?= ("5", Halted)
    , testCase "call arguments override default locals" $ do
        let main' = [0xe0, 0x1f, 0x00, 0x25, 0x09, 0x10, 0xe6, 0xbf, 0x10, 0xba]
            routine = [0x01, 0x00, 0x05, 0xab, 0x01]
            (out, stop, _) = run (bootProg [(64, main'), (74, routine)])
        (out, stop) @?= ("9", Halted)
    , testCase "version 5 routines zero-initialize locals" $ do
        let main' = [0xe0, 0x3f, 0x00, 0x40, 0x10, 0xe6, 0xbf, 0x10, 0xba]
            routine = [0x01, 0xab, 0x01]
            (out, stop, _) = run (bootProgVersion 5 [(64, main'), (0x100, routine)])
        (out, stop) @?= ("0", Halted)
    , testCase "call_1n leaves no discarded result on the stack" $ do
        let main' = [0x9f, 0x25, 0xba]
            routine = [0x00, 0xe6, 0x7f, 7, 0x9b, 1]
            (_, stop, vm) = run (bootProgVersion 5 [(64, main'), (148, routine)])
        stop @?= Halted
        frameEval (NE.head (vmFrames vm)) @?= []
    , testCase "version 5 throw unwinds to the caught routine" $ do
        let main' = [0xe0, 0x3f, 0x00, 0x40, 0x10, 0xe6, 0xbf, 0x10, 0xba]
            catcher = [0x00, 0xb9, 0x10, 0x9f, 0x50, 0x9b, 0x00]
            thrower = [0x00, 0x3c, 42, 0x10]
            (out, stop, _) =
              run (bootProgVersion 5 [(64, main'), (0x100, catcher), (0x140, thrower)])
        (out, stop) @?= ("42", Halted)
    , testCase "call_vn2 leaves no discarded result on the stack" $ do
        let main' = [0xfa, 0x1f, 0xff, 0x00, 0x25, 7, 0xba]
            routine = [0x00, 0xe6, 0x7f, 9, 0x9b, 1]
            (_, stop, vm) = run (bootProgVersion 5 [(64, main'), (148, routine)])
        stop @?= Halted
        frameEval (NE.head (vmFrames vm)) @?= []
    , testCase "a taken branch skips ahead" $
        runProg [0x03, 5, 3, 0xc5, 0xe6, 0x7f, 1, 0xe6, 0x7f, 2, 0xba]
          @?= ("2", Halted)
    , testCase "an untaken branch falls through" $
        runProg [0x02, 5, 3, 0xc5, 0xe6, 0x7f, 1, 0xe6, 0x7f, 2, 0xba]
          @?= ("12", Halted)
    , testCase "store and inc work on globals" $
        runProg [0x0d, 0x10, 0x01, 0x95, 0x10, 0xe6, 0xbf, 0x10, 0xba]
          @?= ("2", Halted)
    , testCase "push and pull use the evaluation stack" $ do
        let prog =
              concat
                [ [0xe8, 0x7f, 7] -- push 7
                , [0xe8, 0x7f, 9] -- push 9
                , [0xe9, 0x7f, 0x10] -- pull g0
                , [0xe6, 0xbf, 0x10] -- print_num g0
                , [0xe6, 0xbf, 0x00] -- print_num sp
                , [0xba]
                ]
        runProg prog @?= ("97", Halted)
    , testCase "random stays in range after seeding" $ do
        let prog =
              concat
                [ [0xe7, 0x3f, 0xff, 0xfb, 0x00] -- random -5 (reseed)
                , [0xe7, 0x7f, 3, 0x10] -- random 3 -> g0
                , [0xe6, 0xbf, 0x10] -- print_num g0
                , [0xba]
                ]
            (out, stop) = runProg prog
        stop @?= Halted
        assertBool ("out of range: " ++ T.unpack out) $
          out `elem` ["1", "2", "3"]
    , testCase "log_shift shifts right logically" $
        runProgVersion 5 [0xbe, 0x02, 0x0f, 0xff, 0xff, 0xff, 0xfc, 0x10, 0xe6, 0xbf, 0x10, 0xba]
          @?= ("4095", Halted)
    , testCase "art_shift preserves the sign bit" $
        runProgVersion 5 [0xbe, 0x03, 0x0f, 0xff, 0xff, 0xff, 0xfc, 0x10, 0xe6, 0xbf, 0x10, 0xba]
          @?= ("-1", Halted)
    , testCase "set_font reports the previous font, or 0 if unavailable" $ do
        -- Select fixed pitch, ask for the graphics font, then query.
        let setFont n = [0xbe, 0x04, 0x7f, n, 0x00, 0xe6, 0xbf, 0x00]
        runProgVersion 5 (concat [setFont 4, setFont 3, setFont 0, [0xba]])
          @?= ("104", Halted)
    , testCase "restore_undo without a saved state stores 0" $
        runProgVersion 5 [0xbe, 0x0a, 0xff, 0x10, 0xe6, 0xbf, 0x10, 0xba]
          @?= ("0", Halted)
    , testCase "restore_undo rewinds memory and resumes save_undo with 2" $ do
        -- Set G0 to 5 and save; print the save result and G0, then
        -- (on the first pass only) set G0 to 9 and undo.
        let prog =
              concat
                [ [0x0d, 0x10, 0x05] -- store G0 5
                , [0xbe, 0x09, 0xff, 0x11] -- save_undo -> G1
                , [0xe6, 0xbf, 0x11, 0xe6, 0xbf, 0x10] -- print_num G1; print_num G0
                , [0x41, 0x11, 0x02, 0xc9] -- je G1 2 ?quit
                , [0x0d, 0x10, 0x09] -- store G0 9
                , [0xbe, 0x0a, 0xff, 0x12] -- restore_undo -> G2
                , [0xba]
                ]
        runProgVersion 5 prog @?= ("1525", Halted)
    , testCase "version 5 save stores 0 or 1 at the save site" $ do
        let prog = [0xb5, 0x10, 0xe6, 0xbf, 0x10, 0xba]
            saveRequest = case run (bootProgVersion 5 [(64, prog)]) of
              (_, SaveRequested _, pending) -> pending
              (_, other, _) -> error ("expected save request, got " ++ show other)
            (outFail, stopFail, _) = run (finishSave False saveRequest)
            (outOk, stopOk, _) = run (finishSave True saveRequest)
        (outFail, stopFail) @?= ("0", Halted)
        (outOk, stopOk) @?= ("1", Halted)
    , testCase "version 5 restore resumes a save with result 2" $ do
        let prog = [0xb6, 0x11, 0xb5, 0x10, 0xe6, 0xbf, 0x10, 0xba]
            vm0 = bootProgVersion 5 [(64, prog)]
            pendingRestore = case run vm0 of
              (_, RestoreRequested, pending) -> pending
              (_, other, _) -> error ("expected restore request, got " ++ show other)
            (saveBytes, pendingSave) = case run (finishRestore Nothing pendingRestore) of
              (_, SaveRequested bytes, pending) -> (bytes, pending)
              (_, other, _) -> error ("expected save request, got " ++ show other)
            (_, _, afterSave) = run (finishSave True pendingSave)
            pendingRestore2 = case run vm0 of
              (_, RestoreRequested, pending) -> pending
              (_, other, _) -> error ("expected restore request, got " ++ show other)
            (out, stop, _) = run (finishRestore (Just saveBytes) pendingRestore2)
        frameEval (NE.head (vmFrames afterSave)) @?= []
        (out, stop) @?= ("2", Halted)
    , testCase "output stream 3 redirects into memory" $ do
        -- Select a table at 0x180, print "hi" (redirected), deselect,
        -- then print "hi" again to the screen.
        let prog =
              concat
                [ [0xf3, 0x4f, 0x03, 0x01, 0x80] -- output_stream 3 0x180
                , [0xb2, 0xb5, 0xc5] -- print "hi"
                , [0xf3, 0x3f, 0xff, 0xfd] -- output_stream -3
                , [0xb2, 0xb5, 0xc5] -- print "hi"
                , [0xba]
                ]
            (out, stop, vm) = run (bootProg [(64, prog)])
            mem = vmMemory vm
        (out, stop) @?= ("hi", Halted)
        peekWord mem 0x180 @?= 2
        peekByte mem 0x182 @?= fromIntegral (fromEnum 'h')
        peekByte mem 0x183 @?= fromIntegral (fromEnum 'i')
    , testCase "boot announces screen splitting in Flags 1" $ do
        let (_, _, vm) = runProgVM [0xba]
        assertBool "Flags 1 bit 5 clear" $
          testBit (peekByte (vmMemory vm) 0x01) 5
    , testCase "version 5 boot measures the screen in character units" $ do
        let (_, _, vm) = runProgVMVersion 5 [0xba]
            mem = vmMemory vm
        (peekWord mem 0x22, peekWord mem 0x24) @?= (80, 25)
        (peekByte mem 0x26, peekByte mem 0x27) @?= (1, 1)
    , testCase "version 5 boot refuses the unsupported Flags 2 requests" $ do
        let vm = boot (storyBytes (mkStoryVersion 5 [(0x10, 0xffff)] []))
        peekWord (vmMemory vm) 0x10 @?= 0xfe57
    , testCase "upper window text overlays and stays out of output" $ do
        -- Split off two rows, print "hi" up top, "hi" below, then
        -- reselect the upper window (cursor back to the top left) and
        -- overprint "X".
        let prog =
              concat
                [ [0xea, 0x7f, 2] -- split_window 2
                , [0xeb, 0x7f, 1] -- set_window 1
                , [0xb2, 0xb5, 0xc5] -- print "hi"
                , [0xeb, 0x7f, 0] -- set_window 0
                , [0xb2, 0xb5, 0xc5] -- print "hi"
                , [0xeb, 0x7f, 1] -- set_window 1
                , [0xb2, 0x93, 0xa5] -- print "X"
                , [0xba]
                ]
            (out, stop, vm) = runProgVM prog
        (out, stop) @?= ("hi", Halted)
        toList (upperLines (vmUpper vm)) @?= ["Xi", ""]
    , testCase "the upper window remembers each character's text style" $ do
        let prog =
              concat
                [ [0xea, 0x7f, 1] -- split_window 1
                , [0xeb, 0x7f, 1] -- set_window 1
                , [0xf1, 0x7f, 1] -- set_text_style reverse
                , [0xb2, 0xb5, 0xc5] -- print "hi"
                , [0xf1, 0x7f, 0] -- set_text_style roman
                , [0xb2, 0x93, 0xa5] -- print "X"
                , [0xba]
                ]
            (_, _, vm) = runProgVMVersion 4 prog
        upperSpans (vmUpper vm) @?= [[(1, "hi"), (0, "X")]]
    , testCase "erasing the lower window marks a page break in the output" $ do
        let prog =
              concat
                [ [0xb2, 0xb5, 0xc5] -- print "hi"
                , [0xed, 0x7f, 0] -- erase_window 0
                , [0xb2, 0x93, 0xa5] -- print "X"
                , [0xba]
                ]
        runProgVersion 4 prog @?= ("hi\fX", Halted)
    , testCase "the upper window never scrolls" $ do
        -- In a one-row window, "a" lands on the row and the text
        -- after the new-line falls off the bottom.
        let printANewlineB = [0xb2, 0x18, 0xa7, 0x9c, 0xa5] -- print "a^b"
            splitTo n =
              [0xea, 0x7f, n, 0xeb, 0x7f, 1] ++ printANewlineB ++ [0xba]
            (_, _, clipped) = runProgVM (splitTo 1)
            (_, _, roomy) = runProgVM (splitTo 2)
        toList (upperLines (vmUpper clipped)) @?= ["a"]
        toList (upperLines (vmUpper roomy)) @?= ["a", "b"]
    , testCase "splitting clears the upper window" $ do
        let prog =
              concat
                [ [0xea, 0x7f, 1] -- split_window 1
                , [0xeb, 0x7f, 1] -- set_window 1
                , [0xb2, 0xb5, 0xc5] -- print "hi"
                , [0xea, 0x7f, 1] -- split_window 1 again
                , [0xba]
                ]
            (_, _, vm) = runProgVM prog
        toList (upperLines (vmUpper vm)) @?= [""]
    , testCase "output_stream 2 transcribes and tracks Flags 2" $ do
        let prog =
              concat
                [ [0xf3, 0x7f, 0x02] -- output_stream 2
                , [0xb2, 0xb5, 0xc5] -- print "hi"
                , [0xf3, 0x3f, 0xff, 0xfe] -- output_stream -2
                , [0xb2, 0xb5, 0xc5] -- print "hi"
                , [0xba]
                ]
            (out, stop, vm) = runProgVM prog
        (out, stop) @?= ("hihi", Halted)
        fst (takeTranscript vm) @?= "hi"
        transcriptOn vm @?= False
    , testCase "the story can start a transcript through Flags 2" $ do
        let prog =
              concat
                [ [0xe2, 0x57, 0x10, 0x01, 0x01] -- storeb 0x10 1 1
                , [0xb2, 0xb5, 0xc5] -- print "hi"
                , [0xba]
                ]
            (_, _, vm) = runProgVM prog
        fst (takeTranscript vm) @?= "hi"
    , localOption (mkTimeout 2000000) $
        testCase "restart preserves the transcript bit" $ do
          -- Branch past the restart once the transcript bit is found
          -- set; a lost bit would loop forever (hence the timeout).
          let prog =
                concat
                  [ [0x10, 0x10, 0x01, 0x00] -- loadb 0x10 1 -> sp
                  , [0x41, 0x00, 0x01, 0xc6] -- je sp 1 ?past-restart
                  , [0xf3, 0x7f, 0x02] -- output_stream 2
                  , [0xb7] -- restart
                  , [0xb2, 0xb5, 0xc5] -- print "hi"
                  , [0xba]
                  ]
              (out, stop, vm) = runProgVM prog
          (out, stop) @?= ("hi", Halted)
          fst (takeTranscript vm) @?= "hi"
    , testCase "sound_effect bleeps reach the frontend" $ do
        let prog =
              concat
                [ [0xf5, 0x7f, 0x01] -- sound_effect 1 (high bleep)
                , [0xf5, 0x7f, 0x02] -- sound_effect 2 (low bleep)
                , [0xf5, 0x5f, 0x03, 0x00] -- sound_effect 3 0 (sampled, ignored)
                , [0xba]
                ]
            (_, _, vm) = runProgVM prog
        fst (takeBeeps vm) @?= 2
    , testCase "input echoes into a running transcript" $ do
        let prog =
              concat
                [ [0xf3, 0x7f, 0x02] -- output_stream 2
                , [0xe4, 0x0f, 0x01, 0x80, 0x01, 0xc0] -- sread
                , [0xba]
                ]
            vm0 =
              bootProg
                [(64, prog), (0x100, dictBytes), (0x180, [20]), (0x1c0, [5])]
            (_, s1, vm1) = run vm0
        s1 @?= NeedInput
        let (_, s2, vm2) = run (provideInput "go east" vm1)
        s2 @?= Halted
        fst (takeTranscript vm2) @?= "go east\n"
    , testCase "read fills the text and parse buffers" $ do
        let prog = [0xe4, 0x0f, 0x01, 0x80, 0x01, 0xc0, 0xba]
            vm0 =
              bootProg
                [(64, prog), (0x100, dictBytes), (0x180, [20]), (0x1c0, [5])]
            (out1, stop1, vm1) = run vm0
        (out1, stop1) @?= ("", NeedInput)
        let vm2 = provideInput "go  EAST" vm1
            (_, stop2, vm3) = run vm2
            mem = vmMemory vm3
        stop2 @?= Halted
        -- The text buffer holds the lower-cased line, zero-terminated.
        [peekByte mem (0x181 + i) | i <- [0 .. 8]]
          @?= map (fromIntegral . fromEnum) "go  east\NUL"
        -- Two words: "go" found in the dictionary, "east" not.
        peekByte mem 0x1c1 @?= 2
        peekWord mem 0x1c2 @?= 0x0107
        peekByte mem 0x1c4 @?= 2
        peekByte mem 0x1c5 @?= 1
        peekWord mem 0x1c6 @?= 0
        peekByte mem 0x1c8 @?= 4
        peekByte mem 0x1c9 @?= 5
    , testCase "version 5 aread stores length, positions, and the terminator" $ do
        let prog = [0xe4, 0x0f, 0x01, 0x80, 0x01, 0xc0, 0x10, 0xba]
            vm0 =
              bootProgVersion
                5
                [(64, prog), (0x100, dictBytesVersion 5), (0x180, [20, 0]), (0x1c0, [5, 0])]
            (out1, stop1, vm1) = run vm0
        (out1, stop1) @?= ("", NeedInput)
        let vm2 = provideInput "go  EAST" vm1
            (_, stop2, vm3) = run vm2
            mem = vmMemory vm3
        stop2 @?= Halted
        peekVar 16 vm3 @?= 13
        peekByte mem 0x181 @?= 8
        [peekByte mem (0x182 + i) | i <- [0 .. 7]]
          @?= map (fromIntegral . fromEnum) "go  east"
        peekByte mem 0x1c1 @?= 2
        peekWord mem 0x1c2 @?= 0x0107
        peekByte mem 0x1c4 @?= 2
        peekByte mem 0x1c5 @?= 2
        peekWord mem 0x1c6 @?= 0
        peekByte mem 0x1c8 @?= 4
        peekByte mem 0x1c9 @?= 6
    , testCase "version 5 aread honors terminating-character tables" $ do
        let prog =
              concat
                [ [0xf3, 0x7f, 0x02]
                , [0xe4, 0x0f, 0x01, 0x80, 0x01, 0xc0, 0x10]
                , [0xba]
                ]
            vm0 =
              bootProgVersion
                5
                [ (0x2e, wordBytes 0x140)
                , (64, prog)
                , (0x100, dictBytesVersion 5)
                , (0x140, [46, 0])
                , (0x180, [20, 0])
                , (0x1c0, [5, 0])
                ]
            (_, stop1, vm1) = run vm0
            vm2 = provideInputTerminated 46 "go east" vm1
            (_, stop2, vm3) = run vm2
            mem = vmMemory vm3
        stop1 @?= NeedInput
        inputTerminators vm1 @?= [13, 46]
        stop2 @?= Halted
        peekVar 16 vm3 @?= 46
        peekByte mem 0x181 @?= 7
        [peekByte mem (0x182 + i) | i <- [0 .. 6]]
          @?= map (fromIntegral . fromEnum) "go east"
        fst (takeTranscript vm3) @?= "go east.\n"
    , testCase "tokenise honors unsorted user dictionaries and preserve flag" $ do
        let userDict = [0, 9, 0xff, 0xfe] ++ concatMap entry ["sword", "go"]
            entry w =
              concatMap wordBytes (encodeWord (readHeader (mkStoryVersion 5 [] [])) w) ++ [0, 0, 0]
            prog = [0xfb, 0x01, 0x01, 0x80, 0x01, 0xc0, 0x01, 0x40, 0x01, 0xba]
            vm0 =
              bootProgVersion
                5
                [ (64, prog)
                , (0x100, dictBytesVersion 5)
                , (0x140, userDict)
                , (0x180, 20 : 8 : map (fromIntegral . fromEnum) "go  east")
                , (0x1c0, [5, 0, 0xaa, 0xbb, 0xcc, 0xdd, 0x11, 0x22, 0x33, 0x44])
                ]
            (_, stop, vm) = run vm0
            mem = vmMemory vm
        stop @?= Halted
        peekByte mem 0x1c1 @?= 2
        peekWord mem 0x1c2 @?= 0x014d
        peekByte mem 0x1c4 @?= 2
        peekByte mem 0x1c5 @?= 2
        [peekByte mem (0x1c6 + i) | i <- [0 .. 3]] @?= [0x11, 0x22, 0x33, 0x44]
    , testCase "encode_text writes dictionary-form bytes" $ do
        let encoded = concatMap wordBytes (encodeWord (readHeader (mkStoryVersion 5 [] [])) "sword")
            prog = [0xfc, 0x14, 0x01, 0x80, 5, 0, 0x01, 0xa0, 0xba]
            vm0 =
              bootProgVersion
                5
                [ (64, prog)
                , (0x180, map (fromIntegral . fromEnum) "sword")
                ]
            (_, stop, vm) = run vm0
            mem = vmMemory vm
        stop @?= Halted
        [peekByte mem (0x1a0 + i) | i <- [0 .. 5]] @?= encoded
    , testCase "copy_table preserves overlapping source bytes" $ do
        let prog = [0xfd, 0x07, 0x01, 0x80, 0x01, 0x82, 4, 0xba]
            vm0 = bootProgVersion 5 [(64, prog), (0x180, [1, 2, 3, 4])]
            (_, stop, vm) = run vm0
            mem = vmMemory vm
        stop @?= Halted
        [peekByte mem (0x180 + i) | i <- [0 .. 5]] @?= [1, 2, 1, 2, 3, 4]
    , testCase "copy_table with a negative size copies forwards" $ do
        -- Copying a table one byte onto itself fills it with its first
        -- byte.
        let prog = [0xfd, 0x03, 0x01, 0x80, 0x01, 0x81, 0xff, 0xfc, 0xba]
            vm0 = bootProgVersion 5 [(64, prog), (0x180, [1, 2, 3, 4, 5])]
            (_, stop, vm) = run vm0
            mem = vmMemory vm
        stop @?= Halted
        [peekByte mem (0x180 + i) | i <- [0 .. 4]] @?= [1, 1, 1, 1, 1]
    , testCase "print_table in the upper window starts each row at the cursor column" $ do
        let prog =
              concat
                [ [0xea, 0x7f, 3] -- split_window 3
                , [0xeb, 0x7f, 1] -- set_window 1
                , [0xef, 0x5f, 2, 3] -- set_cursor 2 3
                , [0xfe, 0x15, 0x01, 0x80, 3, 2, 0, 0xba] -- print_table 0x180 3 2; quit
                ]
            vm0 = bootProgVersion 5 [(64, prog), (0x180, [97, 0, 99, 100, 49, 50])]
            (_, stop, vm) = run vm0
        stop @?= Halted
        toList (upperLines (vmUpper vm)) @?= ["", "  a c", "  d12"]
    , testCase "print_table prints a text rectangle" $
        let prog = [0xfe, 0x15, 0x01, 0x80, 3, 2, 0, 0xba]
            (out, stop, _) = run (bootProgVersion 5 [(64, prog), (0x180, map (fromIntegral . fromEnum) "abcd12")])
         in (out, stop) @?= ("abc\nd12", Halted)
    , testCase "scan_table finds a matching word and stores its address" $ do
        let table = concatMap wordBytes [10, 20, 30]
            -- scan_table 20 0x140 3 -> G0 ?(next); quit
            code = [0xf7, 0x03, 0x00, 0x14, 0x01, 0x40, 0x00, 0x03, 0x10, 0xc2, 0xba]
            (_, stop, vm) = run (bootProgVersion 4 [(64, code), (0x140, table)])
        stop @?= Halted
        peekVar 16 vm @?= 0x142
    , testCase "scan_table reports a miss as zero" $ do
        let table = concatMap wordBytes [10, 20, 30]
            -- scan_table 99 0x140 3 -> G0 ?(next); quit
            code = [0xf7, 0x03, 0x00, 0x63, 0x01, 0x40, 0x00, 0x03, 0x10, 0xc2, 0xba]
            (_, stop, vm) = run (bootProgVersion 4 [(64, code), (0x140, table)])
        stop @?= Halted
        peekVar 16 vm @?= 0
    , testCase "version 4 splitting keeps the upper window" $ do
        -- Unlike version 3, a version 4 screen split leaves the existing
        -- upper-window contents in place, dropping only the rows the new
        -- height no longer covers.
        let prog =
              concat
                [ [0xea, 0x7f, 2] -- split_window 2
                , [0xeb, 0x7f, 1] -- set_window 1
                , [0xb2, 0xb5, 0xc5] -- print "hi"
                , [0xea, 0x7f, 1] -- split_window 1 again
                , [0xba] -- quit
                ]
            (_, stop, vm) = run (bootProgVersion 4 [(64, prog)])
        stop @?= Halted
        toList (upperLines (vmUpper vm)) @?= ["hi"]
    , testCase "the boot seed steers the random sequence" $ do
        -- Draw four values and print them; a different boot seed must
        -- give a different sequence.
        let draw = [0xe7, 0x7f, 9, 0x10, 0xe6, 0xbf, 0x10] -- random 9 -> g0; print_num g0
            prog = concat (replicate 4 draw) ++ [0xba]
            drawnWith s = let (out, _, _) = run (bootProgSeeded s [(64, prog)]) in out
        assertBool "two seeds produced the same sequence" $
          drawnWith 1 /= drawnWith 2
    , testCase "a negative random argument seeds a predictable sequence" $ do
        -- random with a negative argument reseeds to a fixed sequence,
        -- so the draws afterwards no longer depend on the boot seed.
        let reseed = [0xe7, 0x3f, 0xff, 0xf9, 0x00] -- random -7 (discard)
            draw = [0xe7, 0x7f, 9, 0x10, 0xe6, 0xbf, 0x10]
            prog = reseed ++ concat (replicate 4 draw) ++ [0xba]
            drawnWith s = let (out, _, _) = run (bootProgSeeded s [(64, prog)]) in out
        drawnWith 1 @?= drawnWith 2
    ]

-- | The bundled czech conformance suite, at versions 3, 4, and 5.
-- czech needs no input: it prints its results and quits.
conformanceTests :: TestTree
conformanceTests =
  testGroup
    "czech conformance"
    [ czechCase "test/stories/czech.z3" 3 349
    , czechCase "test/stories/czech.z4" 4 367
    , czechCase "test/stories/czech.z5" 5 406
    ]
  where
    czechCase :: FilePath -> Int -> Int -> TestTree
    czechCase path version passed = testCase path $ do
      bytes <- BS.readFile path
      zVersion (readHeader (fromStory bytes)) @?= version
      let (out, stop, _) = run (boot bytes)
      stop @?= Halted
      let summary = "Passed: " <> T.pack (show passed) <> ", Failed: 0"
      assertBool
        ("expected " ++ show summary ++ " in czech output")
        (summary `T.isInfixOf` out)

-- | A precise input\/output fixture: a purpose-built story compiled
-- from Inform 6 source (see @tools\/build-tests.sh@), the scripted
-- input to feed it, and the exact output it must print (frozen by
-- @tools\/gen-expected.sh@).
data Precise = Precise
  { preciseName :: FilePath
  -- ^ The story's file name, used as the test label.
  , preciseStory :: BS.ByteString
  , preciseInput :: T.Text
  , preciseExpected :: T.Text
  }

-- | Where the precise-test stories live, relative to the repository.
preciseDir :: FilePath
preciseDir = "test" </> "stories" </> "precise"

-- | Load every compiled story under 'preciseDir' together with its
-- input (@.in@, empty if absent) and expected output (@.out@).
loadPrecise :: IO [Precise]
loadPrecise = mapM load . sort . filter isStory =<< listDirectory preciseDir
  where
    isStory n = takeExtension n `elem` [".z3", ".z4"]
    load n = do
      let base = preciseDir </> dropExtension n
      story <- BS.readFile (preciseDir </> n)
      input <- readTextIfPresent (base <> ".in")
      expected <- decodeUtf8 <$> BS.readFile (base <> ".out")
      pure (Precise n story input expected)
    readTextIfPresent path = do
      present <- doesFileExist path
      if present then decodeUtf8 <$> BS.readFile path else pure T.empty

-- | Drive a booted machine over a scripted input stream exactly as the
-- console frontend does, and return the text it prints.  Input is not
-- echoed; each 'NeedInput' consumes text through the next line break or
-- terminating character, and each 'NeedChar' one character.  Running
-- out of input ends the run as end-of-file would.  Save and restore
-- requests are answered as a successful save and a declined restore,
-- enough to step through those paths without a file system.
playScript :: VM -> T.Text -> T.Text
playScript = go True T.empty
  where
    go atLineStart acc vm input =
      let (raw, stop, vm') = run vm
          out = T.filter (/= pageBreak) raw
          acc' = acc <> out
          atLineStart' = if T.null out then atLineStart else T.last out == '\n'
       in case stop of
            Halted -> finish atLineStart' acc'
            SaveRequested _ -> go atLineStart' acc' (finishSave True vm') input
            RestoreRequested -> go atLineStart' acc' (finishRestore Nothing vm') input
            NeedInput
              | T.null input -> finish atLineStart' acc'
              | otherwise ->
                  let (line, term, rest) = breakInput vm' input
                   in go atLineStart' acc' (provideInputTerminated term line vm') rest
            NeedChar -> case T.uncons input of
              Nothing -> finish atLineStart' acc'
              Just (c, rest) -> go atLineStart' acc' (provideChar (charZscii c) vm') rest
    finish atLineStart acc
      | atLineStart = acc
      | otherwise = acc <> "\n"
    breakInput vm = scanInput T.empty
      where
        hdr = vmHeader vm
        mem = vmMemory vm
        terminators = inputTerminators vm
        scanInput acc t = case T.uncons t of
          Nothing -> (acc, 13, T.empty)
          Just (c, rest) -> case charToZsciiInStory mem hdr c of
            Just code
              | code `elem` terminators -> (acc, code, rest)
            _ -> scanInput (acc <> T.singleton c) rest
    charZscii c = if c == '\n' then 13 else fromIntegral (fromEnum c)

-- | Precise input\/output tests: each purpose-built story is driven
-- over its scripted input and its printed output must match the frozen
-- expected transcript exactly.
preciseTests :: [Precise] -> TestTree
preciseTests fixtures =
  testGroup "precise stories" (map preciseTest fixtures)
  where
    preciseTest fx =
      testCase (preciseName fx) $
        playScript (boot (preciseStory fx)) (preciseInput fx)
          @?= preciseExpected fx

-- | Checks against the bundled story files.
storyTests :: [Story] -> TestTree
storyTests stories =
  testGroup "story files" (map storyTest stories)
  where
    storyTest story =
      testGroup (storyPath story) (basicTests ++ saveTests)
      where
        spec = storySpec story
        mem = storyMemory story
        known = specKnownObjects spec
        intro = specIntro spec
        basicTests =
          [ testCase "reports its version" $
              zVersion (readHeader mem) @?= specVersion spec
          , testCase "declared length fits the file" $
              assertBool "file length exceeds actual size" $
                fileLength (readHeader mem) <= memorySize mem
          , testCase "checksum verifies" $
              assertBool "checksum mismatch" $
                checksumValid mem (readHeader mem)
          , testCase "dictionary words all look up" $ do
              let hdr = readHeader mem
                  dict = readDictionary mem hdr
                  words' = allWords mem hdr dict
              assertBool "suspiciously small dictionary" $
                dictEntryCount dict >= specMinWords spec
              -- Entries containing spaces are legal but deliberately
              -- unmatchable (their padding differs from typed input), so
              -- only space-free words are expected to round-trip.
              let misses =
                    [ w
                    | w <- words'
                    , not (T.any (== ' ') w)
                    , isNothing (lookupWord mem hdr dict w)
                    ]
              take 5 misses @?= []
          , testCase "object tree is well-founded" $ do
              let hdr = readHeader mem
                  count = Obj.objectCount mem hdr
                  childrenOf o =
                    takeWhile (/= 0) $
                      iterate (Obj.sibling mem hdr) (Obj.child mem hdr o)
                  wellPlaced o =
                    Obj.parent mem hdr o == 0
                      || o `elem` childrenOf (Obj.parent mem hdr o)
              assertBool
                "suspiciously few objects"
                (count >= specMinObjects spec)
              assertBool "orphaned object" (all wellPlaced [1 .. count])
          , testCase "known object names appear" $ do
              let hdr = readHeader mem
                  count = Obj.objectCount mem hdr
                  names = map (Obj.shortName mem hdr) [1 .. count]
              sequence_
                [ assertBool (T.unpack name ++ " missing") (name `elem` names)
                | name <- known
                ]
          , testCase "boots and runs to the first prompt" $ do
              let (out, stop, _) = run (boot (originalBytes mem))
              -- Version 4 games commonly pause first for a keypress.
              assertBool
                ("unexpected first stop: " ++ show stop)
                (stop `elem` [NeedInput, NeedChar])
              assertBool "no output before the prompt" (not (T.null out))
              sequence_
                [ assertBool (T.unpack s ++ " missing") (s `T.isInfixOf` out)
                | s <- intro
                ]
          ]
        -- Stories that open with a yes/no question (rather than a
        -- normal prompt) would misread these scripted commands.
        saveTests
          | null intro = []
          | otherwise =
              [ testCase "a saved game restores in a fresh machine" $ do
                  -- Play a move, save, and capture the Quetzal bytes.
                  let (_, _, vm1) = run (boot (originalBytes mem))
                      (_, s2, vm3) = run (provideInput "north" vm1)
                  s2 @?= NeedInput
                  let (_, s3, vm5) = run (provideInput "save" vm3)
                  bytes <- case s3 of
                    SaveRequested b -> pure b
                    other -> assertFailure ("expected a save request: " ++ show other)
                  -- Continue after a successful save...
                  let (outA, sA, vmA) = run (finishSave True vm5)
                  -- ...and separately, restore the bytes in a fresh machine.
                  let (_, _, f1) = run (boot (originalBytes mem))
                      (_, sR, f3) = run (provideInput "restore" f1)
                  sR @?= RestoreRequested
                  let (outB, sB, vmB) = run (finishRestore (Just bytes) f3)
                  (outB, sB) @?= (outA, sA)
                  vmPC vmB @?= vmPC vmA
                  vmFrames vmB @?= vmFrames vmA
                  let dynamic vm =
                        [ peekByte (vmMemory vm) i
                        | i <- [0x40 .. staticBase (vmHeader vm) - 1]
                        ]
                  dynamic vmB @?= dynamic vmA
              , testCase "restoring garbage reports failure to the story" $ do
                  let (_, _, vm1) = run (boot (originalBytes mem))
                      (_, sR, vm2) = run (provideInput "restore" vm1)
                  sR @?= RestoreRequested
                  let (out, stop, _) = run (finishRestore (Just "not a save") vm2)
                  stop @?= NeedInput
                  assertBool "story kept running" (not (T.null out))
              ]
