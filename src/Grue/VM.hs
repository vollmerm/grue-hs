-- | The state of a running Z-machine.
--
-- The machine consists of story memory, a program counter, a stack of
-- routine call frames, and a random number generator.  Output text
-- accumulates in a buffer that the frontend flushes; input is
-- requested by pausing execution (see "Grue.Interp").
--
-- All state is immutable: each operation produces a new 'VM'.
module Grue.VM
  ( VM (..)
  , Frame (..)
  , PendingInput (..)
  , UndoState (..)
  , boot
  , bootWithSeed

    -- * Variables
  , readVar
  , writeVar
  , peekVar
  , pokeVar

    -- * The current frame
  , pushEval
  , popEval

    -- * Output
  , emit
  , takeOutput
  , pageBreak

    -- * The transcript (output stream 2)
  , transcriptOn
  , setTranscript
  , emitTranscript
  , takeTranscript

    -- * The upper window and screen state
  , UpperWindow (..)
  , Cell (..)
  , upperLines
  , upperSpans
  , splitUpper
  , selectWindow
  , writeUpper
  , setCursor
  , cursorPosition
  , eraseWindow
  , eraseLine
  , setTextStyle
  , selectFont
  , setBufferMode

    -- * Sound
  , emitBeep
  , takeBeeps

    -- * Random numbers
  , Rng
  , seededRng
  , nextRandom
  ) where

import Data.Bits (clearBit, complement, setBit, shiftR, testBit, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word16, Word64, Word8)
import Grue.Header
import Grue.Instruction (Branch)
import Grue.Memory

-- | One routine activation.
data Frame = Frame
  { frameLocals :: Seq Word16
  -- ^ The routine's local variables (up to 15).
  , frameEval :: [Word16]
  -- ^ This routine's portion of the evaluation stack, topmost first.
  , frameReturnPC :: Int
  -- ^ Where execution resumes after this routine returns.
  , frameDiscardResult :: Bool
  -- ^ Whether the caller discards the routine's return value.
  , frameStore :: Word8
  -- ^ The variable that receives this routine's return value.
  , frameArgs :: Int
  -- ^ How many arguments the call supplied, recorded for save files.
  }
  deriving (Eq, Show)

-- | A paused request that the frontend must complete: a line of
-- player input, or the file transfer for a save or restore.  The save
-- and restore cases remember how their outcome is reported back to the
-- story.
data PendingInput
  = PendingRead
      -- | Byte address of the text buffer.
      Int
      -- | Byte address of the parse buffer.
      Int
      -- | The result variable for version-5 @aread@.
      (Maybe Word8)
  | -- | A single keypress for @read_char@; the store variable receives
    -- the ZSCII code.
    PendingReadChar Word8
  | PendingSaveBranch Branch
  | PendingSaveStore Int Word8
  | PendingRestoreBranch Branch
  | PendingRestoreStore Word8
  deriving (Eq, Show)

-- | The upper window: a fixed region at the top of the screen the story
-- draws on after selecting it with @set_window@.  In version 3 it sits
-- below the interpreter's status line; from version 4 the game draws its
-- own status region here instead.  Printing overlays whatever is already
-- there, and the window never scrolls.
data UpperWindow = UpperWindow
  { upperHeight :: Int
  -- ^ How many screen rows the window occupies.
  , upperCursor :: (Int, Int)
  -- ^ Where the next character lands: row and column, zero-based.
  , upperRows :: Seq (Seq Cell)
  -- ^ The window's rows, exactly 'upperHeight' of them, stored
  -- unpadded: columns beyond a row's end are blank.
  }
  deriving (Eq, Show)

-- | One character position in the upper window, with the text style
-- it was printed in (see 'vmTextStyle').
data Cell = Cell
  { cellChar :: !Char
  , cellStyle :: !Int
  }
  deriving (Eq, Show)

-- | The plain text of each upper-window row.
upperLines :: UpperWindow -> Seq Text
upperLines = fmap (T.pack . map cellChar . toList) . upperRows

-- | Each upper-window row as runs of text sharing a style, paired with
-- that style, left to right.
upperSpans :: UpperWindow -> [[(Int, Text)]]
upperSpans = map spans . toList . upperRows
  where
    spans =
      map (\run -> (cellStyle (NE.head run), T.pack (map cellChar (toList run))))
        . NE.groupBy (\a b -> cellStyle a == cellStyle b)
        . toList

-- | A machine state recorded by @save_undo@: memory, the call stack,
-- and the address of the instruction's store byte, where a later
-- @restore_undo@ resumes.
data UndoState = UndoState
  { undoMemory :: Memory
  , undoFrames :: NonEmpty Frame
  , undoPC :: Int
  }
  deriving (Eq, Show)

-- | The complete machine state.
data VM = VM
  { vmMemory :: Memory
  , vmHeader :: Header
  , vmPC :: Int
  , vmFrames :: NonEmpty Frame
  -- ^ Call frames, current routine first.  The base frame is the
  -- story's top-level execution, which never returns.
  , vmRng :: Rng
  , vmOutput :: [Text]
  -- ^ Buffered output, most recent chunk first.
  , vmTranscript :: [Text]
  -- ^ Buffered game-transcript text (output stream 2), most recent
  -- chunk first, for the frontend to write somewhere durable.
  , vmWindow :: Int
  -- ^ The window receiving output: 0 for the scrolling lower
  -- window, 1 for the upper.
  , vmUpper :: UpperWindow
  , vmTextStyle :: Int
  -- ^ The active text style, a bitmask of reverse video (1), bold (2),
  -- italic (4) and fixed pitch (8), as set by @set_text_style@.
  , vmFont :: Int
  -- ^ The font chosen by @set_font@: 1 for the normal font, 4 for
  -- fixed pitch.
  , vmBufferMode :: Bool
  -- ^ Whether lower-window output is buffered for word-wrapping
  -- (@buffer_mode@); on by default.
  , vmBeeps :: Int
  -- ^ Bleeps requested by @sound_effect@ and not yet sounded.
  , vmTables :: [(Int, Int)]
  -- ^ Active memory output streams (stream 3), innermost first:
  -- the table's byte address and the number of characters written
  -- so far.  While any is active, output goes there instead of the
  -- screen.
  , vmPending :: Maybe PendingInput
  , vmUndo :: Maybe UndoState
  -- ^ The state saved by the most recent @save_undo@, if any.
  }
  deriving (Eq, Show)

-- | Build the initial machine state from story file bytes, seeding the
-- random number generator with a fixed value so that runs are
-- reproducible.
boot :: ByteString -> VM
boot = bootWithSeed 0x2a

-- | Build the initial machine state with an explicit random seed.
-- Frontends pass a seed drawn from the environment for genuine
-- unpredictability during play; the fixed-seed 'boot' keeps tests and
-- transcripts deterministic.
bootWithSeed :: Word64 -> ByteString -> VM
bootWithSeed seed story =
  VM
    { vmMemory = mem
    , vmHeader = hdr
    , vmPC = initialPC hdr
    , vmFrames = baseFrame :| []
    , vmRng = seededRng seed
    , vmOutput = []
    , vmTranscript = []
    , vmWindow = 0
    , vmUpper = UpperWindow 0 (0, 0) Seq.empty
    , vmTextStyle = 0
    , vmFont = 1
    , vmBufferMode = True
    , vmBeeps = 0
    , vmTables = []
    , vmPending = Nothing
    , vmUndo = Nothing
    }
  where
    loaded = fromStory story
    mem
      | peekByte loaded 0x00 <= 3 =
          -- Bit 5 of Flags 1 announces that screen splitting is
          -- available.
          pokeByte 0x01 (peekByte loaded 0x01 .|. 0x20) loaded
      | otherwise = stampCapabilities loaded
    hdr = readHeader mem
    baseFrame = Frame Seq.empty [] 0 False 0 0

-- | Announce version 4 display capabilities in the header and record
-- the interpreter's identity and screen size.  Flags 1 advertises only
-- a fixed-space font (bit 4): the frontends print the upper window in a
-- fixed-pitch font but do not render the bold, italic or reverse text
-- styles, and colours, pictures, sound and timed input are likewise not
-- provided.  From version 5 the screen and font are also measured in
-- units, one unit per character cell, and the Flags 2 requests for
-- pictures, the mouse, sound and menus are refused.
stampCapabilities :: Memory -> Memory
stampCapabilities mem =
  version5
    . pokeByte 0x01 0x10
    . pokeByte 0x1e 6 -- interpreter number: IBM PC
    . pokeByte 0x1f 0x41 -- interpreter version: 'A'
    . pokeByte 0x20 25 -- screen height in lines
    . pokeByte 0x21 80 -- screen width in characters
    $ mem
  where
    version5
      | peekByte mem 0x00 >= 5 =
          pokeWord 0x10 (peekWord mem 0x10 .&. complement 0x1a8)
            . pokeWord 0x22 80 -- screen width in units
            . pokeWord 0x24 25 -- screen height in units
            . pokeByte 0x26 1 -- font width in units
            . pokeByte 0x27 1 -- font height in units
      | otherwise = id

-- | Apply a function to the current (topmost) frame.
onFrame :: (Frame -> Frame) -> VM -> VM
onFrame f vm =
  vm {vmFrames = f (NE.head frames) :| NE.tail frames}
  where
    frames = vmFrames vm

-- | Push a value on the evaluation stack.
pushEval :: Word16 -> VM -> VM
pushEval v = onFrame (\f -> f {frameEval = v : frameEval f})

-- | Pop the top of the evaluation stack.  Popping an empty stack is a
-- story bug.
popEval :: VM -> (Word16, VM)
popEval vm = case frameEval (NE.head (vmFrames vm)) of
  [] -> error "Grue.VM.popEval: evaluation stack underflow"
  (v : rest) -> (v, onFrame (\f -> f {frameEval = rest}) vm)

-- | Read a variable by number: 0 pops the stack, 1 to 15 are locals of
-- the current routine, 16 to 255 are globals.
readVar :: Word8 -> VM -> (Word16, VM)
readVar 0 vm = popEval vm
readVar n vm = (peekVar n vm, vm)

-- | Write a variable by number: 0 pushes on the stack.
writeVar :: Word8 -> Word16 -> VM -> VM
writeVar 0 v vm = pushEval v vm
writeVar n v vm = pokeVar n v vm

-- | Read a variable without consuming stack: 0 reads the top of the
-- stack in place.  This is the behaviour required for indirect
-- variable references (@inc@, @load@ and friends).
peekVar :: Word8 -> VM -> Word16
peekVar n vm
  | n == 0 = case frameEval (NE.head (vmFrames vm)) of
      [] -> error "Grue.VM.peekVar: evaluation stack underflow"
      (v : _) -> v
  | n <= 15 = localVar
  | otherwise = peekWord (vmMemory vm) (globalAddr vm n)
  where
    locals = frameLocals (NE.head (vmFrames vm))
    localVar = case Seq.lookup (fromIntegral n - 1) locals of
      Just v -> v
      Nothing ->
        error ("Grue.VM.peekVar: no local variable " ++ show n)

-- | Write a variable without growing the stack: 0 replaces the top of
-- the stack in place, as indirect variable references require.
pokeVar :: Word8 -> Word16 -> VM -> VM
pokeVar n v vm
  | n == 0 = case frameEval (NE.head (vmFrames vm)) of
      [] -> error "Grue.VM.pokeVar: evaluation stack underflow"
      (_ : rest) -> onFrame (\f -> f {frameEval = v : rest}) vm
  | n <= 15 =
      onFrame
        (\f -> f {frameLocals = Seq.update (fromIntegral n - 1) v (frameLocals f)})
        vm
  | otherwise =
      vm {vmMemory = pokeWord (globalAddr vm n) v (vmMemory vm)}

-- | The byte address of a global variable (numbers 16 to 255).
globalAddr :: VM -> Word8 -> Int
globalAddr vm n = globalsAddr (vmHeader vm) + 2 * (fromIntegral n - 16)

-- | Append a chunk of output text.
emit :: Text -> VM -> VM
emit t vm = vm {vmOutput = t : vmOutput vm}

-- | The character marking, in output text, the point where the lower
-- window was cleared.  A screen-based frontend discards the story text
-- shown before it; a plain text stream may simply drop the marker.
pageBreak :: Char
pageBreak = '\f'

-- | Remove and return all buffered output, oldest first.
takeOutput :: VM -> (Text, VM)
takeOutput vm = (T.concat (reverse (vmOutput vm)), vm {vmOutput = []})

-- | Whether the game transcript (output stream 2) is running: bit 0
-- of Flags 2, which the story may also set or clear directly.
transcriptOn :: VM -> Bool
transcriptOn vm = testBit (peekWord (vmMemory vm) 0x10) 0

-- | Turn the game transcript on or off.  The standard requires the
-- @output_stream@ opcode to keep this Flags 2 bit in step.
setTranscript :: Bool -> VM -> VM
setTranscript on vm =
  vm {vmMemory = pokeWord 0x10 (adjust (peekWord (vmMemory vm) 0x10)) (vmMemory vm)}
  where
    adjust = if on then (`setBit` 0) else (`clearBit` 0)

-- | Append a chunk of transcript text.
emitTranscript :: Text -> VM -> VM
emitTranscript t vm = vm {vmTranscript = t : vmTranscript vm}

-- | Remove and return all buffered transcript text, oldest first.
takeTranscript :: VM -> (Text, VM)
takeTranscript vm =
  (T.concat (reverse (vmTranscript vm)), vm {vmTranscript = []})

-- | Give the upper window a new height.  In version 3 a screen split
-- always clears the window to blanks; from version 4 the existing
-- contents are kept, with rows added or dropped to match the new
-- height, and the cursor left where it is unless the window has shrunk
-- past it.
splitUpper :: Int -> VM -> VM
splitUpper n vm
  | zVersion (vmHeader vm) <= 3 =
      vm {vmUpper = UpperWindow n (0, 0) (Seq.replicate n Seq.empty)}
  | otherwise =
      vm {vmUpper = UpperWindow n cursor (fit n (upperRows old))}
  where
    old = vmUpper vm
    (row, col) = upperCursor old
    cursor = if row < n then (row, col) else (0, 0)
    fit h ls = Seq.take h (ls <> Seq.replicate h Seq.empty)

-- | Select the window that receives output.  Whenever the upper
-- window is selected, its cursor moves to the top left.
selectWindow :: Int -> VM -> VM
selectWindow 1 vm =
  vm {vmWindow = 1, vmUpper = (vmUpper vm) {upperCursor = (0, 0)}}
selectWindow _ vm = vm {vmWindow = 0}

-- | Print text into the upper window at its cursor, in the current
-- text style.  Characters overlay whatever is already on the row; a
-- new-line moves to the start of the next row.  The window never
-- scrolls, so anything printed below the bottom row is discarded.
writeUpper :: Text -> VM -> VM
writeUpper t vm = vm {vmUpper = go (vmUpper vm) t}
  where
    style = vmTextStyle vm
    go w s =
      let (chunk, rest) = T.break (== '\n') s
       in case T.uncons rest of
            Nothing -> overlay chunk w
            Just (_, more) -> go (advance (overlay chunk w)) more
    advance w = w {upperCursor = (fst (upperCursor w) + 1, 0)}
    overlay chunk w@(UpperWindow height (row, col) ls)
      | T.null chunk || row >= height = w
      | otherwise =
          w
            { upperRows = Seq.adjust' place row ls
            , upperCursor = (row, col + T.length chunk)
            }
      where
        cells = Seq.fromList [Cell c style | c <- T.unpack chunk]
        place line =
          let padded = line <> Seq.replicate (max 0 (col - Seq.length line)) (Cell ' ' 0)
           in Seq.take col padded <> cells <> Seq.drop (col + Seq.length cells) padded

-- | Move the upper window's cursor.  Rows and columns are given
-- one-based, as the @set_cursor@ opcode supplies them.
setCursor :: Int -> Int -> VM -> VM
setCursor row col vm =
  vm {vmUpper = (vmUpper vm) {upperCursor = (max 0 (row - 1), max 0 (col - 1))}}

-- | The upper window's cursor, one-based (row, column), as reported by
-- @get_cursor@.
cursorPosition :: VM -> (Int, Int)
cursorPosition vm = (row + 1, col + 1)
  where
    (row, col) = upperCursor (vmUpper vm)

-- | Clear a window, or the whole screen.  Window 1 blanks the upper
-- window and window 0 clears the lower one, which is signalled to the
-- frontend with a 'pageBreak' in the output.  The whole-screen form -2
-- clears both, and -1 also collapses the split.
eraseWindow :: Int -> VM -> VM
eraseWindow w vm = case w of
  0 -> clearLower vm
  1 -> blankUpper vm
  (-2) -> clearLower (blankUpper vm)
  (-1) -> clearLower (selectWindow 0 (splitUpper 0 vm))
  _ -> vm
  where
    clearLower = emit (T.singleton pageBreak)
    blankUpper v =
      let h = upperHeight (vmUpper v)
       in v {vmUpper = UpperWindow h (0, 0) (Seq.replicate h Seq.empty)}

-- | Erase from the upper window's cursor to the end of its current row.
-- Stored rows are unpadded, so truncating to the cursor column blanks
-- the remainder.
eraseLine :: VM -> VM
eraseLine vm
  | row < upperHeight w =
      vm {vmUpper = w {upperRows = Seq.adjust' (Seq.take col) row (upperRows w)}}
  | otherwise = vm
  where
    w = vmUpper vm
    (row, col) = upperCursor w

-- | Set the text style: a bitmask combining reverse video, bold, italic
-- and fixed pitch.  Style 0 (roman) clears all of them; others
-- accumulate.
setTextStyle :: Int -> VM -> VM
setTextStyle 0 vm = vm {vmTextStyle = 0}
setTextStyle s vm = vm {vmTextStyle = vmTextStyle vm .|. s}

-- | Select a font, returning the previous one, or 0 when the font is
-- unavailable and nothing changes.  Only the normal font (1) and the
-- fixed-pitch font (4) are provided; font 0 reports the current font
-- without changing it.
selectFont :: Int -> VM -> (Int, VM)
selectFont 0 vm = (vmFont vm, vm)
selectFont font vm
  | font `elem` [1, 4] = (vmFont vm, vm {vmFont = font})
  | otherwise = (0, vm)

-- | Turn word-wrap buffering of the lower window on or off.
setBufferMode :: Bool -> VM -> VM
setBufferMode on vm = vm {vmBufferMode = on}

-- | Ask the frontend for a bleep.
emitBeep :: VM -> VM
emitBeep vm = vm {vmBeeps = vmBeeps vm + 1}

-- | Remove and return the number of pending bleeps.
takeBeeps :: VM -> (Int, VM)
takeBeeps vm = (vmBeeps vm, vm {vmBeeps = 0})

-- | A small splitmix-style pseudo-random number generator.  The
-- Z-machine only needs uniform values in small ranges, and keeping the
-- generator local avoids an external dependency.
newtype Rng = Rng Word64
  deriving (Eq, Show)

-- | A generator seeded from the given value.
seededRng :: Word64 -> Rng
seededRng = Rng

-- | A uniformly distributed value in @[1, range]@, with the advanced
-- generator.
nextRandom :: Int -> Rng -> (Int, Rng)
nextRandom range (Rng s0) = (1 + fromIntegral (z3 `mod` fromIntegral range), Rng s1)
  where
    s1 = s0 + 0x9e3779b97f4a7c15
    z1 = (s1 `xor` (s1 `shiftR` 30)) * 0xbf58476d1ce4e5b9
    z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
    z3 = z2 `xor` (z2 `shiftR` 31)
