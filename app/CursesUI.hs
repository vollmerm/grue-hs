{-# LANGUAGE OverloadedStrings #-}

-- | A full-screen curses interface.
--
-- The top row is the traditional version 3 status line (current room
-- on the left; score and turns, or the time, on the right), followed
-- by the story's upper window whenever the screen is split.  The rest
-- of the screen scrolls story text, word-wrapped to the terminal
-- width, with line editing at the prompt and a [MORE] pause when more
-- than a screenful arrives at once.
module CursesUI (play) where

import Control.Exception (finally)
import Control.Monad (replicateM_, void, when, zipWithM_)
import Data.Bits (testBit)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word16, Word64)
import Files
import Grue.Header (zVersion)
import Grue.Interp
import Grue.VM
import Grue.ZString (charToZsciiInStory, zsciiToCharInStory)
import Text.Printf (printf)
import UI.HSCurses.Curses qualified as Curses
import UI.HSCurses.CursesHelper qualified as CursesHelper

-- | Story text shown so far, as logical (unwrapped) lines with the
-- newest first.  The head is the line still being added to.
type Scrollback = [Text]

-- | How much scrollback to retain.
scrollbackLimit :: Int
scrollbackLimit = 500

play :: Word64 -> BS.ByteString -> IO ()
play seed story =
  (CursesHelper.start >> loop NotAsked [""] (bootWithSeed seed story))
    `finally` CursesHelper.end

loop :: ScriptFile -> Scrollback -> VM -> IO ()
loop script buf vm0 = do
  let (raw, stop, vm1) = run vm0
      (scriptText, vm2) = takeTranscript vm1
      (beeps, vm) = takeBeeps vm2
      -- Text before the last page break was cleared from the screen.
      (shown, out) = case T.breakOnEnd (T.singleton pageBreak) raw of
        ("", whole) -> (buf, whole)
        (_, afterBreak) -> ([""], afterBreak)
  replicateM_ beeps Curses.beep
  paged <- addOutput vm shown out
  (script', buf') <- flushScript vm script paged scriptText
  case stop of
    Halted -> do
      let final = append buf' "\n[The story has ended. Press any key.]"
      render vm final ""
      void (CursesHelper.getKey (render vm final ""))
    NeedInput -> do
      (line, term) <- editLine vm buf'
      let echoed = line <> inputSuffix vm term <> "\n"
      loop script' (append buf' echoed) (provideInputTerminated term line vm)
    NeedChar -> do
      render vm buf' ""
      key <- CursesHelper.getKey (render vm buf' "")
      loop script' buf' (provideChar (keyCode key) vm)
    SaveRequested bytes -> do
      let prompt = append buf' "Save to file: "
      name <- editPrompt vm prompt
      let buf'' = append prompt (name <> "\n")
      ok <- writeSave name bytes
      loop script' buf'' (finishSave ok vm)
    RestoreRequested -> do
      let prompt = append buf' "Restore from file: "
      name <- editPrompt vm prompt
      let buf'' = append prompt (name <> "\n")
      bytes <- readSave name
      loop script' buf'' (finishRestore bytes vm)

-- | Write transcript text to its file, asking for the file name on
-- first use.  An empty name or a write failure turns the transcript
-- file off for the rest of the session.
flushScript :: VM -> ScriptFile -> Scrollback -> Text -> IO (ScriptFile, Scrollback)
flushScript vm script buf t
  | T.null t = pure (script, buf)
  | otherwise = case script of
      Declined -> pure (Declined, buf)
      ScriptTo path -> do
        script' <- appendScript path t
        pure (script', buf)
      NotAsked -> do
        let prompt = append buf "Script to file: "
        name <- editPrompt vm prompt
        let buf' = append prompt (name <> "\n")
        script' <- maybe (pure Declined) (`startScript` t) (scriptPath name)
        pure (script', buf')

-- | Add output text to the scrollback, splitting at new-lines.
append :: Scrollback -> Text -> Scrollback
append [] t = append [""] t
append (open : rest) t = case T.split (== '\n') t of
  [] -> open : rest
  (s : ss) -> take scrollbackLimit (reverse ss ++ (open <> s) : rest)

-- | Add story output to the scrollback, pausing on a "[MORE]" prompt
-- whenever more than a screenful arrives at once, so nothing scrolls
-- past unread.
addOutput :: VM -> Scrollback -> Text -> IO Scrollback
addOutput vm buf out = do
  (rows, cols) <- Curses.scrSize
  let width = max 20 (cols - 1)
      top = topRow vm
      textRows = max 1 (rows - top)
      pageRows = max 1 (textRows - 1)
      buf' = append buf out
      allRows = concatMap (wrapLine width) (reverse buf')
      total = length allRows
      -- How many display rows still need reading: the rows of every
      -- line the output touches, including the open line it extends.
      open = case buf of
        (o : _) -> o
        [] -> ""
      touched = case T.split (== '\n') out of
        [] -> []
        (s : ss) -> (open <> s) : ss
      new = sum (map (length . wrapLine width) touched)
      reveal k = do
        Curses.erase
        _ <- drawTop vm cols
        drawLines top (lastN pageRows (take k allRows))
        inReverse (Curses.mvWAddStr Curses.stdScr (rows - 1) 0 "[MORE]")
        Curses.refresh
      page k
        | total - k <= textRows = pure buf'
        | otherwise = do
            let k' = min total (k + pageRows)
            reveal k'
            _ <- CursesHelper.getKey (reveal k')
            page k'
  page (max 0 (total - new))

-- | Read one line of input, echoing at the end of the scrollback.
editLine :: VM -> Scrollback -> IO (Text, Word16)
editLine vm = editWithTerminators vm (inputTerminators vm)

editPrompt :: VM -> Scrollback -> IO Text
editPrompt vm buf = fst <$> editWithTerminators vm [13] buf

editWithTerminators :: VM -> [Word16] -> Scrollback -> IO (Text, Word16)
editWithTerminators vm terminators buf = edit ""
  where
    hdr = vmHeader vm
    mem = vmMemory vm
    edit input = do
      render vm buf input
      key <- CursesHelper.getKey (render vm buf input)
      case key of
        Curses.KeyChar '\n' -> pure (input, 13)
        Curses.KeyChar '\r' -> pure (input, 13)
        Curses.KeyEnter -> pure (input, 13)
        Curses.KeyBackspace -> edit (T.dropEnd 1 input)
        Curses.KeyChar c
          | c == '\b' || c == '\DEL' -> edit (T.dropEnd 1 input)
          | c >= ' ' ->
              case charToZsciiInStory mem hdr c of
                Just code
                  | code `elem` terminators -> pure (input, code)
                _ -> edit (input <> T.singleton c)
        other
          | Just code <- zsciiKeyCode other
          , code `elem` terminators ->
              pure (input, code)
        _ -> edit input

inputSuffix :: VM -> Word16 -> Text
inputSuffix vm code
  | code == 13 = ""
  | otherwise =
      maybe T.empty T.singleton (zsciiToCharInStory (vmMemory vm) (vmHeader vm) code)

-- | The ZSCII code of a keypress for @read_char@.  Enter becomes 13;
-- other keys pass through their character code.
keyCode :: Curses.Key -> Word16
keyCode = fromMaybe 13 . zsciiKeyCode

zsciiKeyCode :: Curses.Key -> Maybe Word16
zsciiKeyCode key = case key of
  Curses.KeyChar '\n' -> Just 13
  Curses.KeyChar '\r' -> Just 13
  Curses.KeyEnter -> Just 13
  Curses.KeyChar c -> Just (fromIntegral (fromEnum c))
  Curses.KeyUp -> Just 129
  Curses.KeyDown -> Just 130
  Curses.KeyLeft -> Just 131
  Curses.KeyRight -> Just 132
  Curses.KeyF n
    | n >= 1 && n <= 12 -> Just (fromIntegral (132 + n))
  _ -> Nothing

-- | Redraw the whole screen: status line, any upper window, story
-- text, pending input.
render :: VM -> Scrollback -> Text -> IO ()
render vm buf input = do
  (rows, cols) <- Curses.scrSize
  Curses.erase
  top <- drawTop vm cols
  let width = max 20 (cols - 1)
      textRows = max 1 (rows - top)
      wrapped = concatMap (wrapLine width) (reverse (withInput buf))
      visible = lastN textRows wrapped
  drawLines top visible
  let cursorRow = top + length visible - 1
      cursorCol = maybe 0 T.length (lastMaybe visible)
  Curses.wMove Curses.stdScr (max top cursorRow) (min (cols - 1) cursorCol)
  Curses.refresh
  where
    withInput [] = [input]
    withInput (open : rest) = (open <> input) : rest
    lastMaybe xs = if null xs then Nothing else Just (last xs)

-- | Draw the fixed top of the screen -- the status line (versions 1 to
-- 3 only) and the story's upper window, if split -- returning the first
-- row left for scrolling story text.
drawTop :: VM -> Int -> IO Int
drawTop vm cols = do
  when (hasStatusLine vm) (drawStatus cols (statusLine vm))
  zipWithM_ (drawSpans (cols - 1)) [statusRows ..] (upperSpans (vmUpper vm))
  pure (topRow vm)
  where
    statusRows = if hasStatusLine vm then 1 else 0

-- | Versions 1 to 3 show an interpreter-drawn status line on the top
-- row; version 4 games draw their own status region using the upper
-- window instead.
hasStatusLine :: VM -> Bool
hasStatusLine vm = zVersion (vmHeader vm) <= 3

-- | The first screen row that scrolling story text may use: below the
-- status line (if any) and the upper window.
topRow :: VM -> Int
topRow vm = (if hasStatusLine vm then 1 else 0) + upperHeight (vmUpper vm)

-- | Draw lines of text down the screen from a starting row.
drawLines :: Int -> [Text] -> IO ()
drawLines top =
  zipWithM_
    (\r line -> Curses.mvWAddStr Curses.stdScr r 0 (T.unpack line))
    [top ..]

-- | Draw a row of styled text runs from the left edge, cut off at a
-- width.
drawSpans :: Int -> Int -> [(Int, Text)] -> IO ()
drawSpans width row spans = do
  Curses.wMove Curses.stdScr row 0
  mapM_ draw (clip width spans)
  where
    draw (style, t) = inStyle style (Curses.wAddStr Curses.stdScr (T.unpack t))
    clip room ((style, t) : rest)
      | room > 0 = (style, T.take room t) : clip (room - T.length t) rest
    clip _ _ = []

-- | Run a drawing action in a Z-machine text style: reverse video,
-- bold, and italic (shown underlined).  Fixed pitch needs nothing,
-- since every character on a terminal already has the same width.
inStyle :: Int -> IO () -> IO ()
inStyle style draw = do
  Curses.wAttrSet Curses.stdScr (attr, Curses.Pair 0)
  draw
  Curses.wAttrSet Curses.stdScr (Curses.attr0, Curses.Pair 0)
  where
    attr =
      foldr
        (\(bit, set) a -> set a (testBit style bit))
        Curses.attr0
        [(0, Curses.setReverse), (1, Curses.setBold), (2, Curses.setUnderline)]

-- | Run a drawing action with reverse video switched on.
inReverse :: IO () -> IO ()
inReverse = inStyle 1

-- | The last @n@ elements of a list.
lastN :: Int -> [a] -> [a]
lastN n xs = drop (max 0 (length xs - n)) xs

-- | Draw the reverse-video status bar on the top row.
drawStatus :: Int -> StatusLine -> IO ()
drawStatus cols status =
  inReverse (Curses.mvWAddStr Curses.stdScr 0 0 (T.unpack line))
  where
    left = " " <> statusRoom status
    right = T.pack $ case statusRight status of
      ScoreMoves score moves ->
        printf "Score: %d  Moves: %d " score moves
      HoursMins hours mins ->
        let (hour, half)
              | hours == 0 = (12 :: Int, "am")
              | hours < 12 = (hours, "am")
              | hours == 12 = (12, "pm")
              | otherwise = (hours - 12, "pm")
         in printf "Time: %d:%02d %s " hour mins (half :: String)
    gap = cols - T.length left - T.length right
    line
      | gap >= 1 = left <> T.replicate gap " " <> right
      | otherwise = T.take (cols - 1) (left <> " " <> right)

-- | Wrap one logical line to a width, breaking at spaces where
-- possible.  An empty line still occupies one screen row.
wrapLine :: Int -> Text -> [Text]
wrapLine width t
  | T.length t <= width = [t]
  | otherwise = line : wrapLine width rest
  where
    (chunk, overflow) = T.splitAt width t
    (line, rest) = case T.breakOnEnd " " chunk of
      (kept, tail')
        | T.null kept -> (chunk, overflow)
        | otherwise -> (T.stripEnd kept, tail' <> overflow)
