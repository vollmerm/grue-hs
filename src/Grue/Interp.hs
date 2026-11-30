{-# LANGUAGE OverloadedStrings #-}

-- | Instruction execution: the heart of the interpreter.
--
-- Execution is pure.  'run' advances the machine until it either needs
-- a line of player input or halts, accumulating output text along the
-- way; the frontend prints the text, gathers input, and resumes with
-- 'provideInput' or 'provideInputTerminated'.
module Grue.Interp
  ( Stop (..)
  , run
  , inputTerminators
  , provideInput
  , provideInputTerminated
  , provideChar
  , finishSave
  , finishRestore

    -- * The status line
  , StatusLine (..)
  , RightStatus (..)
  , statusLine
  ) where

import Control.Monad (unless, void)
import Control.Monad.State
import Data.Bits (complement, shiftL, shiftR, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.Char (toLower)
import Data.Int (Int16)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word16, Word8)
import Grue.Dictionary
import Grue.Header
import Grue.Instruction
import Grue.Memory
import Grue.Object qualified as Obj
import Grue.Quetzal
import Grue.VM
import Grue.ZString

-- | Why execution paused.
data Stop
  = -- | The @read@ opcode wants a line of input; resume with
    -- 'provideInput' followed by 'run'.
    NeedInput
  | -- | The @read_char@ opcode wants a single keypress; resume with
    -- 'provideChar' followed by 'run'.
    NeedChar
  | -- | The story wants these bytes written somewhere durable; report
    -- the outcome with 'finishSave' and 'run' again.
    SaveRequested ByteString
  | -- | The story wants a previously saved game back; supply the file
    -- with 'finishRestore' and 'run' again.
    RestoreRequested
  | -- | The story has ended.
    Halted
  deriving (Eq, Show)

-- | A computation over machine state.
type Z = State VM

-- | Run until input is needed or the story quits.  Returns the output
-- accumulated since the last flush.
run :: VM -> (Text, Stop, VM)
run vm0 = case runState step vm0 of
  (Nothing, vm) -> run vm
  (Just stop, vm) ->
    let (out, vm') = takeOutput vm in (out, stop, vm')

-- | Decode and execute one instruction.
step :: Z (Maybe Stop)
step = do
  vm <- get
  let (inst, storeAt, next) = decodeForExec (vmMemory vm) (vmHeader vm) (vmPC vm)
  put vm {vmPC = next}
  exec storeAt inst

-- | The value of an operand.  Reading a variable operand may pop the
-- evaluation stack, so operands are evaluated left to right.
value :: Operand -> Z Word16
value (LargeConst w) = pure w
value (SmallConst b) = pure (fromIntegral b)
value (ByVariable v) = state (readVar v)

values :: [Operand] -> Z [Word16]
values = traverse value

-- | Store a result if the instruction has a store variable.
storeTo :: Maybe Word8 -> Word16 -> Z ()
storeTo Nothing _ = pure ()
storeTo (Just v) w = modify (writeVar v w)

-- | Act on a branch: if the condition matches the branch sense, either
-- jump or return from the current routine.
branchOn :: Maybe Branch -> Bool -> Z ()
branchOn Nothing _ = pure ()
branchOn (Just b) cond
  | cond /= branchWhen b = pure ()
  | otherwise = case branchDest b of
      BranchReturnFalse -> returnValue 0
      BranchReturnTrue -> returnValue 1
      BranchAddr a -> modify (\vm -> vm {vmPC = a})

-- | Return from the current routine, storing the result where the
-- call asked for it.
returnValue :: Word16 -> Z ()
returnValue w = do
  vm <- get
  case vmFrames vm of
    _ :| [] -> error "Grue.Interp: return from the top level"
    f :| (g : rest) -> do
      put vm {vmFrames = g :| rest, vmPC = frameReturnPC f}
      unless (frameDiscardResult f) $
        modify (writeVar (frameStore f) w)

-- | Call a routine.  Calling address 0 is legal and simply produces
-- the result 0.
callRoutine :: Word16 -> [Word16] -> Maybe Word8 -> Bool -> Z ()
callRoutine 0 _ st False = storeTo st 0
callRoutine 0 _ _ True = pure ()
callRoutine packed args st discard = do
  vm <- get
  let mem = vmMemory vm
      hdr = vmHeader vm
      addr = packedToByte hdr packed
      count = fromIntegral (peekByte mem addr)
      initials
        | zVersion hdr >= 5 = replicate count 0
        | otherwise = [peekWord mem (addr + 1 + 2 * i) | i <- [0 .. count - 1]]
      locals = zipWith fromMaybe initials (map Just args ++ repeat Nothing)
      entry
        | zVersion hdr >= 5 = addr + 1
        | otherwise = addr + 1 + 2 * count
      frame =
        Frame
          { frameLocals = Seq.fromList locals
          , frameEval = []
          , frameReturnPC = vmPC vm
          , frameDiscardResult = discard
          , frameStore = fromMaybe 0 st
          , frameArgs = length args
          }
  put
    vm
      { vmFrames = NE.cons frame (vmFrames vm)
      , vmPC = entry
      }

-- | Interpret a machine word as signed.
signed :: Word16 -> Int
signed = fromIntegral . fromIntegral @Word16 @Int16

-- | Truncate a signed value back to a machine word.
unsigned :: Int -> Word16
unsigned = fromIntegral

-- | Emit text: to the selected window normally (lower-window text
-- also reaches any running transcript), or into the story's memory
-- table while a stream 3 redirection is active (each character lands
-- as a ZSCII byte, new-lines as code 13).
output :: Text -> Z ()
output t = do
  vm <- get
  case vmTables vm of
    []
      | vmWindow vm == 1 -> put (writeUpper t vm)
      | otherwise ->
          put (emit t (if transcriptOn vm then emitTranscript t vm else vm))
    (table, count) : rest -> do
      let codes = mapMaybe (charToZsciiInStory (vmMemory vm) (vmHeader vm)) (T.unpack t)
          place i code = pokeByte (table + 2 + count + i) (fromIntegral code)
          mem = foldr (uncurry place) (vmMemory vm) (zip [0 ..] codes)
      put vm {vmMemory = mem, vmTables = (table, count + length codes) : rest}

-- | Execute one decoded instruction.
exec :: Maybe Int -> Instruction -> Z (Maybe Stop)
exec storeAt (Instruction op operands st br text) = case op of
  -- Comparisons and jumps
  Je -> branchy $ \vs -> case vs of
    (a : others) -> pure (a `elem` others)
    [] -> badOperands
  Jl -> branch2 $ \a b -> pure (signed a < signed b)
  Jg -> branch2 $ \a b -> pure (signed a > signed b)
  Jz -> branch1 $ \a -> pure (a == 0)
  CheckArgCount -> branch1 $ \n ->
    gets (\vm -> fromIntegral n <= frameArgs (NE.head (vmFrames vm)))
  Jin -> branch2 $ \a b ->
    withWorld (\mem hdr -> Obj.parent mem hdr (obj a) == obj b)
  Test -> branch2 $ \bitmap flags -> pure (bitmap .&. flags == flags)
  TestAttr -> branch2 $ \o a ->
    withWorld (\mem hdr -> Obj.testAttr mem hdr (obj o) (fromIntegral a))
  DecChk -> continue $ do
    (ref, limit) <- val2
    v <- adjustVar ref (subtract 1)
    branchOn br (signed v < signed limit)
  IncChk -> continue $ do
    (ref, limit) <- val2
    v <- adjustVar ref (+ 1)
    branchOn br (signed v > signed limit)
  Jump -> continue $ do
    offset <- val1
    modify (\vm -> vm {vmPC = vmPC vm + signed offset - 2})
  -- Arithmetic and logic
  Add -> arith (+)
  Sub -> arith (-)
  Mul -> arith (*)
  Div -> arithSigned quot
  Mod -> arithSigned rem
  Or -> arith (.|.)
  And -> arith (.&.)
  Not -> continue $ do
    a <- val1
    storeTo st (complement a)
  -- Variables
  Store -> continue $ do
    (ref, v) <- val2
    modify (pokeVar (fromIntegral ref) v)
  Load -> continue $ do
    ref <- val1
    v <- gets (peekVar (fromIntegral ref))
    storeTo st v
  Inc -> continue $ do
    ref <- val1
    void (adjustVar ref (+ 1))
  Dec -> continue $ do
    ref <- val1
    void (adjustVar ref (subtract 1))
  Push -> continue $ do
    v <- val1
    modify (pushEval v)
  Pop -> continue (void (state popEval))
  Catch -> continue $ do
    vm <- get
    storeTo st (fromIntegral (NE.length (vmFrames vm) - 1))
  Throw -> continue $ do
    (v, frameId) <- val2
    throwToFrame v frameId
  Pull -> continue $ do
    ref <- val1
    v <- state popEval
    modify (pokeVar (fromIntegral ref) v)
  -- Memory access
  Loadw -> continue $ do
    (base, idx) <- val2
    v <- gets (\vm -> peekWord (vmMemory vm) (arrayAddr base (2 * idx)))
    storeTo st v
  Loadb -> continue $ do
    (base, idx) <- val2
    v <- gets (\vm -> peekByte (vmMemory vm) (arrayAddr base idx))
    storeTo st (fromIntegral v)
  Storew -> continue $ do
    (base, idx, v) <- val3
    onMemory (pokeWord (arrayAddr base (2 * idx)) v)
  Storeb -> continue $ do
    (base, idx, v) <- val3
    onMemory (pokeByte (arrayAddr base idx) (fromIntegral v))
  ScanTable -> continue $ do
    vals <- values operands
    (x, table, len, form) <- case vals of
      [a, b, c] -> pure (a, b, c, 0x82)
      [a, b, c, d] -> pure (a, b, c, d)
      _ -> badOperands
    mem <- gets vmMemory
    let stride = fromIntegral (form .&. 0x7f)
        readField a
          | testBit form 7 = peekWord mem a
          | otherwise = fromIntegral (peekByte mem a)
        fields = [fromIntegral table + i * stride | i <- [0 .. fromIntegral len - 1]]
    case filter ((== x) . readField) fields of
      (a : _) -> storeTo st (fromIntegral a) >> branchOn br True
      [] -> storeTo st 0 >> branchOn br False
  -- Objects
  GetParent -> continue $ do
    o <- val1
    v <- withWorld (\mem hdr -> Obj.parent mem hdr (obj o))
    storeTo st (fromIntegral v)
  GetSibling -> treeStep Obj.sibling
  GetChild -> treeStep Obj.child
  SetAttr -> continue $ do
    (o, a) <- val2
    onWorld (\hdr -> Obj.setAttr hdr (obj o) (fromIntegral a))
  ClearAttr -> continue $ do
    (o, a) <- val2
    onWorld (\hdr -> Obj.clearAttr hdr (obj o) (fromIntegral a))
  InsertObj -> continue $ do
    (o, dest) <- val2
    onWorld (\hdr -> Obj.insertObject hdr (obj o) (obj dest))
  RemoveObj -> continue $ do
    o <- val1
    onWorld (\hdr -> Obj.removeObject hdr (obj o))
  GetProp -> continue $ do
    (o, p) <- val2
    v <- withWorld (\mem hdr -> Obj.propertyValue mem hdr (obj o) (fromIntegral p))
    storeTo st v
  GetPropAddr -> continue $ do
    (o, p) <- val2
    v <- withWorld (\mem hdr -> Obj.propertyAddr mem hdr (obj o) (fromIntegral p))
    storeTo st (fromIntegral v)
  GetNextProp -> continue $ do
    (o, p) <- val2
    v <- withWorld (\mem hdr -> Obj.nextProperty mem hdr (obj o) (fromIntegral p))
    storeTo st (fromIntegral v)
  GetPropLen -> continue $ do
    addr <- val1
    v <- gets (\vm -> Obj.propertyLen (vmMemory vm) (vmHeader vm) (fromIntegral addr))
    storeTo st (fromIntegral v)
  PutProp -> continue $ do
    (o, p, v) <- val3
    onWorld (\hdr -> Obj.putProperty hdr (obj o) (fromIntegral p) v)
  -- Printing
  Print -> continue $ output (fromMaybe T.empty text)
  PrintRet -> continue $ do
    output (fromMaybe T.empty text <> "\n")
    returnValue 1
  NewLine -> continue $ output "\n"
  PrintChar -> continue $ do
    code <- val1
    vm <- get
    output (maybe T.empty T.singleton (zsciiToCharInStory (vmMemory vm) (vmHeader vm) code))
  PrintNum -> continue $ do
    n <- val1
    output (T.pack (show (signed n)))
  PrintAddr -> continue $ do
    addr <- val1
    t <- withWorld (\mem hdr -> decodeStringAt mem hdr (fromIntegral addr))
    output t
  PrintPaddr -> continue $ do
    paddr <- val1
    t <-
      withWorld
        (\mem hdr -> decodeStringAt mem hdr (packedToByte hdr paddr))
    output t
  PrintObj -> continue $ do
    o <- val1
    t <- withWorld (\mem hdr -> Obj.shortName mem hdr (obj o))
    output t
  -- Control
  Call -> doCall
  Call1s -> doCall
  Call1n -> doCallDiscard
  Call2s -> doCall
  Call2n -> doCallDiscard
  CallVs2 -> doCall
  CallVn -> doCallDiscard
  CallVn2 -> doCallDiscard
  Ret -> continue $ do
    v <- val1
    returnValue v
  Rtrue -> continue (returnValue 1)
  Rfalse -> continue (returnValue 0)
  RetPopped -> continue (state popEval >>= returnValue)
  Nop -> continue (pure ())
  -- Randomness
  Random -> continue $ do
    range <- val1
    case compare (signed range) 0 of
      GT -> do
        v <- state $ \vm ->
          let (v, rng) = nextRandom (signed range) (vmRng vm)
           in (v, vm {vmRng = rng})
        storeTo st (unsigned v)
      LT -> do
        modify (\vm -> vm {vmRng = seededRng (fromIntegral (negate (signed range)))})
        storeTo st 0
      EQ -> do
        modify (\vm -> vm {vmRng = advance (vmRng vm)})
        storeTo st 0
  LogShift -> continue $ do
    (n, places) <- val2
    storeTo st (shiftLogical n (signed places))
  ArtShift -> continue $ do
    (n, places) <- val2
    storeTo st (unsigned (shiftArithmetic (signed n) (signed places)))
  -- Input.  From version 4 read also accepts optional time and routine
  -- operands for timed input, which are ignored here.
  Sread -> do
    vals <- values operands
    case vals of
      (tbuf : pbuf : _) -> do
        modify $ \vm ->
          vm
            { vmPending =
                Just
                  (PendingRead (fromIntegral tbuf) (fromIntegral pbuf) st)
            }
        pure (Just NeedInput)
      _ -> badOperands
  ReadChar -> do
    _ <- values operands -- the first operand is 1 (the keyboard)
    modify $ \vm -> vm {vmPending = Just (PendingReadChar (fromMaybe 0 st))}
    pure (Just NeedChar)
  -- The wider world
  Verify ->
    branch0 $
      gets (\vm -> checksumValid (vmMemory vm) (vmHeader vm))
  Piracy -> branch0 (pure True)
  Quit -> pure (Just Halted)
  Restart -> continue $ modify restart
  SaveUndo -> continue $ do
    modify (\vm -> vm {vmUndo = UndoState (vmMemory vm) (vmFrames vm) <$> storeAt})
    storeTo st 1
  RestoreUndo -> continue $ do
    undo <- gets vmUndo
    case undo of
      Nothing -> storeTo st 0
      Just (UndoState mem frames pc) -> modify $ \vm ->
        resumeAfterSave vm vm {vmMemory = mem, vmFrames = frames, vmPC = pc}
  Save
    | Just b <- br -> do
        vm <- get
        put vm {vmPending = Just (PendingSaveBranch b)}
        pure (Just (SaveRequested (saveState vm (branchAt b))))
    | Just var <- st
    , Just resumePC <- storeAt -> do
        vm <- get
        put vm {vmPending = Just (PendingSaveStore resumePC var)}
        pure (Just (SaveRequested (saveState vm resumePC)))
    | otherwise -> continue (pure ())
  Restore
    | Just b <- br -> do
        modify (\vm -> vm {vmPending = Just (PendingRestoreBranch b)})
        pure (Just RestoreRequested)
    | Just var <- st -> do
        modify (\vm -> vm {vmPending = Just (PendingRestoreStore var)})
        pure (Just RestoreRequested)
    | otherwise -> continue (pure ())
  -- Display control
  ShowStatus -> continue (pure ())
  SplitWindow -> continue (val1 >>= modify . splitUpper . fromIntegral)
  SetWindow -> continue (val1 >>= modify . selectWindow . fromIntegral)
  SetCursor -> continue $ do
    (row, col) <- val2
    modify (setCursor (fromIntegral row) (fromIntegral col))
  GetCursor -> continue $ do
    arr <- val1
    (row, col) <- gets cursorPosition
    onMemory
      ( pokeWord (fromIntegral arr) (fromIntegral row)
          . pokeWord (fromIntegral arr + 2) (fromIntegral col)
      )
  SetTextStyle -> continue (val1 >>= modify . setTextStyle . fromIntegral)
  SetColour -> continue (void (values operands))
  SetFont -> continue $ do
    font <- val1
    state (selectFont (fromIntegral font)) >>= storeTo st . fromIntegral
  Tokenise -> continue $ do
    vals <- values operands
    case vals of
      [tbuf, pbuf] -> tokenizeBuffer (fromIntegral tbuf) (fromIntegral pbuf) (0 :: Word16) (0 :: Word16)
      [tbuf, pbuf, dict] -> tokenizeBuffer (fromIntegral tbuf) (fromIntegral pbuf) dict (0 :: Word16)
      [tbuf, pbuf, dict, flag] ->
        tokenizeBuffer (fromIntegral tbuf) (fromIntegral pbuf) dict flag
      _ -> badOperands
  EncodeText -> continue $ do
    (src, len, from, dst) <- val4
    vm <- get
    let hdr = vmHeader vm
        zscii =
          [ fromIntegral (peekByte (vmMemory vm) (fromIntegral src + fromIntegral from + i))
          | i <- [0 .. fromIntegral len - 1]
          ]
        words' = encodeText (vmMemory vm) hdr zscii
        bytes = concatMap wordBytes words'
        mem =
          foldr
            (\(i, b) -> pokeByte (fromIntegral dst + i) b)
            (vmMemory vm)
            (zip [0 ..] bytes)
    put vm {vmMemory = mem}
  CopyTable -> continue $ do
    (first, second, size) <- val3
    onMemory (copyTableBytes (fromIntegral first) (fromIntegral second) (signed size))
  PrintTable -> continue $ do
    vals <- values operands
    case vals of
      [table, width] ->
        printTableFrom (fromIntegral table) (fromIntegral width) 1 0
      [table, width, height] ->
        printTableFrom (fromIntegral table) (fromIntegral width) (fromIntegral height) 0
      [table, width, height, skip] ->
        printTableFrom
          (fromIntegral table)
          (fromIntegral width)
          (fromIntegral height)
          (fromIntegral skip)
      _ -> badOperands
  BufferMode -> continue (val1 >>= modify . setBufferMode . (/= 0))
  EraseWindow -> continue (val1 >>= modify . eraseWindow . signed)
  EraseLine -> continue (void val1 >> modify eraseLine)
  OutputStream -> continue $ do
    vals <- values operands
    case vals of
      (n : rest) -> case signed n of
        2 -> modify (setTranscript True)
        (-2) -> modify (setTranscript False)
        -- The table is an unsigned byte address; it may sit above
        -- 0x8000 in a large story's dynamic memory.
        3 -> case rest of
          (table : _) -> modify $ \vm ->
            vm {vmTables = (fromIntegral table, 0) : vmTables vm}
          [] -> pure ()
        (-3) -> modify closeTable
        _ -> pure ()
      [] -> pure ()
  InputStream -> continue (void (values operands))
  SoundEffect -> continue $ do
    vals <- values operands
    case vals of
      (n : _) | n > 2 -> pure () -- sampled sounds are not provided
      _ -> modify emitBeep
  where
    continue act = Nothing <$ act

    -- The call opcodes differ only in form: the first operand is the
    -- packed routine address and the rest are arguments.
    doCall = continue $ do
      vals <- values operands
      case vals of
        (routine : args) -> callRoutine routine args st False
        [] -> error "Grue.Interp: call with no operands"

    doCallDiscard = continue $ do
      vals <- values operands
      case vals of
        (routine : args) -> callRoutine routine args Nothing True
        [] -> error "Grue.Interp: call with no operands"

    val1 = values operands >>= expect1
    val2 = values operands >>= expect2
    val3 = values operands >>= expect3
    val4 = values operands >>= expect4
    expect1 vs = case vs of
      [a] -> pure a
      _ -> badOperands
    expect2 vs = case vs of
      [a, b] -> pure (a, b)
      _ -> badOperands
    expect3 vs = case vs of
      [a, b, c] -> pure (a, b, c)
      _ -> badOperands
    expect4 vs = case vs of
      [a, b, c, d] -> pure (a, b, c, d)
      _ -> badOperands
    badOperands =
      error ("Grue.Interp: wrong operand count for " ++ show op)

    branchy cond = continue (values operands >>= cond >>= branchOn br)
    branch0 cond = continue (cond >>= branchOn br)
    branch1 cond = continue (val1 >>= cond >>= branchOn br)
    branch2 cond = continue (val2 >>= uncurry cond >>= branchOn br)

    arith f = continue $ do
      (a, b) <- val2
      storeTo st (f a b)

    arithSigned f = continue $ do
      (a, b) <- val2
      if b == 0
        then error "Grue.Interp: division by zero"
        else storeTo st (unsigned (signed a `f` signed b))

    obj = fromIntegral @Word16 @Int

    arrayAddr base offset = fromIntegral (base + offset)

    withWorld f = gets (\vm -> f (vmMemory vm) (vmHeader vm))

    onMemory f = modify (\vm -> vm {vmMemory = f (vmMemory vm)})

    onWorld f = modify (\vm -> vm {vmMemory = f (vmHeader vm) (vmMemory vm)})

    -- get_sibling and get_child both store their result and branch on
    -- it being non-zero.
    treeStep link = continue $ do
      o <- val1
      v <- withWorld (\mem hdr -> link mem hdr (obj o))
      storeTo st (fromIntegral v)
      branchOn br (v /= 0)

    -- Adjust a variable in place through an indirect reference,
    -- returning the new value.
    adjustVar ref f = state $ \vm ->
      let n = fromIntegral ref
          v = unsigned (f (signed (peekVar n vm)))
       in (v, pokeVar n v vm)

    throwToFrame result frameId = do
      modify (unwindFrames (fromIntegral frameId))
      returnValue result

    unwindFrames target vm
      | currentDepth == target = vm
      | currentDepth < target = error ("Grue.Interp.throw: invalid stack frame " ++ show target)
      | otherwise = unwindFrames target (vm {vmFrames = dropCurrent (vmFrames vm)})
      where
        currentDepth = NE.length (vmFrames vm) - 1
        dropCurrent (_ :| []) = error "Grue.Interp.throw: cannot throw to the top level"
        dropCurrent (_ :| (f : rest)) = f :| rest

    advance rng = snd (nextRandom 1 rng)

    shiftLogical n places
      | places >= 0 = unsigned (fromIntegral n `shiftL` places)
      | otherwise = n `shiftR` negate places

    shiftArithmetic n places
      | places >= 0 = n `shiftL` places
      | otherwise = n `div` (2 ^ negate places)

    wordBytes w =
      [fromIntegral (w `shiftR` 8), fromIntegral w]

    -- A positive size copies as if through a temporary buffer, so
    -- overlapping tables come out intact; a negative size copies
    -- forwards a byte at a time, so a table copied one byte onto itself
    -- fills with its first byte.
    copyTableBytes first second size mem
      | second == 0 =
          foldr (\addr -> pokeByte addr 0) mem [first .. first + count - 1]
      | size < 0 =
          foldl (\m i -> pokeByte (second + i) (peekByte m (first + i)) m) mem offsets
      | otherwise =
          foldl
            (\m i -> pokeByte (second + i) (peekByte mem (first + i)) m)
            mem
            offsets
      where
        count = abs size
        offsets = [0 .. count - 1]

    printTableFrom table width height skip = do
      vm <- get
      let mem = vmMemory vm
          -- A zero byte is a blank cell of the rectangle.
          cell 0 = Just ' '
          cell code = zsciiToCharInStory mem (vmHeader vm) (fromIntegral code)
          rowText row =
            T.pack $
              mapMaybe
                (cell . peekByte mem)
                [table + row * (width + skip) + col | col <- [0 .. width - 1]]
          rows = [rowText row | row <- [0 .. height - 1]]
          (cursorRow, cursorCol) = cursorPosition vm
      -- In the upper window each row starts below the previous one at
      -- the original cursor column; elsewhere rows are separated by
      -- new-lines.
      if vmWindow vm == 1 && null (vmTables vm)
        then
          sequence_
            [ modify (setCursor (cursorRow + i) cursorCol) >> output t
            | (i, t) <- zip [0 ..] rows
            ]
        else output (T.intercalate "\n" rows)

    tokenizeBuffer tbuf pbuf dictAddr flag = do
      vm <- get
      let mem = vmMemory vm
          hdr = vmHeader vm
          dict =
            if dictAddr == 0
              then readDictionary mem hdr
              else readDictionaryAt mem hdr (fromIntegral dictAddr)
          line = readTextBuffer mem hdr tbuf
      put vm {vmMemory = writeParseBuffer mem hdr dict pbuf flag line}

-- | Report whether the requested save was written.  Versions 3 and 4
-- see the outcome through the @save@ instruction's branch; version 5
-- stores 0 or 1 in the instruction's result variable.
finishSave :: Bool -> VM -> VM
finishSave ok vm = case vmPending vm of
  Just (PendingSaveBranch b) ->
    execState (branchOn (Just b) ok) vm {vmPending = Nothing}
  Just (PendingSaveStore _ var) ->
    writeVar var (if ok then 1 else 0) vm {vmPending = Nothing}
  _ -> error "Grue.Interp.finishSave: no save is pending"

-- | Complete a requested restore with the bytes of a save file (or
-- 'Nothing' if none could be read).  On success the machine resumes
-- from the moment of the original save, taking that saved @save@
-- instruction's success path (or storing 2 for version 5).  On
-- failure, the pending @restore@ reports 0 or false according to the
-- story version.
finishRestore :: Maybe ByteString -> VM -> VM
finishRestore mbytes vm = case vmPending vm of
  Just (PendingRestoreBranch b) ->
    case attempt =<< mbytes of
      Just restored -> restored
      Nothing -> execState (branchOn (Just b) False) failed
    where
      failed = vm {vmPending = Nothing}
      attempt bytes = case restoreState story bytes of
        Left _ -> Nothing
        Right fresh -> Just (resume fresh)
      story = originalBytes (vmMemory vm)
      resume fresh = execState (branchOn (Just b') True) prepared
        where
          (b', after) = decodeBranch (vmMemory fresh) (vmPC fresh)
          -- The transcript and fixed-pitch bits of Flags 2 survive a
          -- restore, as the standard requires; output and randomness
          -- carry over from the running machine.
          flags2 =
            peekWord (vmMemory fresh) 0x10 .&. complement 0x3
              .|. (peekWord (vmMemory vm) 0x10 .&. 0x3)
          prepared =
            fresh
              { vmPC = after
              , vmMemory = pokeWord 0x10 flags2 (vmMemory fresh)
              , vmOutput = vmOutput vm
              , vmTranscript = vmTranscript vm
              , vmBeeps = vmBeeps vm
              , vmRng = vmRng vm
              }
  Just (PendingRestoreStore var) ->
    case attempt =<< mbytes of
      Just restored -> restored
      Nothing -> writeVar var 0 failed
    where
      failed = vm {vmPending = Nothing}
      attempt bytes = case restoreState story bytes of
        Left _ -> Nothing
        Right fresh -> Just (resume fresh)
      story = originalBytes (vmMemory vm)
      resume fresh = resumeAfterSave vm fresh
  _ -> error "Grue.Interp.finishRestore: no restore is pending"

-- | Resume a restored machine from the point of the original @save@.
resumeAfterSave :: VM -> VM -> VM
resumeAfterSave running fresh = case zVersion (vmHeader fresh) of
  v
    | v <= 4 -> execState (branchOn (Just b) True) prepared
    | otherwise -> writeVar var 2 prepared {vmPC = pc + 1}
  where
    pc = vmPC fresh
    mem = vmMemory fresh
    (b, after) = decodeBranch mem pc
    var = peekByte mem pc
    -- The transcript and fixed-pitch bits of Flags 2 survive a restore,
    -- as the standard requires; output and randomness carry over from the
    -- running machine.
    flags2 =
      peekWord mem 0x10 .&. complement 0x3
        .|. (peekWord (vmMemory running) 0x10 .&. 0x3)
    prepared =
      fresh
        { vmPC = after
        , vmMemory = pokeWord 0x10 flags2 mem
        , vmOutput = vmOutput running
        , vmTranscript = vmTranscript running
        , vmBeeps = vmBeeps running
        , vmRng = vmRng running
        }

-- | Finish the innermost memory output stream: record the character
-- count in the table's first word, as @output_stream -3@ requires.
closeTable :: VM -> VM
closeTable vm = case vmTables vm of
  [] -> vm
  (table, count) : rest ->
    vm
      { vmMemory = pokeWord table (fromIntegral count) (vmMemory vm)
      , vmTables = rest
      }

-- | Start the story over, as the @restart@ opcode requires.  Flags 2
-- is preserved, as the standard demands (so a running transcript
-- keeps going); the random generator and unflushed output also
-- survive.
restart :: VM -> VM
restart vm =
  fresh
    { vmMemory = pokeWord 0x10 (peekWord (vmMemory vm) 0x10) (vmMemory fresh)
    , vmRng = vmRng vm
    , vmOutput = vmOutput vm
    , vmTranscript = vmTranscript vm
    , vmBeeps = vmBeeps vm
    }
  where
    fresh = boot (originalBytes (vmMemory vm))

-- | The ZSCII codes that currently terminate a pending @read@.  Enter
-- (13) always ends the line; version 5 stories may add more codes
-- through the header's terminating-characters table.
inputTerminators :: VM -> [Word16]
inputTerminators vm = case vmPending vm of
  Just PendingRead {} -> 13 : filter (/= 13) (terminatorTable (vmMemory vm) (vmHeader vm))
  _ -> [13]

-- | Complete a pending @read@: store the typed line in the text
-- buffer, tokenize it against the standard dictionary, and fill the
-- parse buffer.  The machine is left ready to 'run' again.  A running
-- transcript receives the input line, as the standard requires.
provideInput :: Text -> VM -> VM
provideInput = provideInputTerminated 13

-- | Complete a pending @read@ with an explicit terminating character.
-- Version 5 @aread@ stores that ZSCII code in its result variable.
provideInputTerminated :: Word16 -> Text -> VM -> VM
provideInputTerminated terminator input vm = case vmPending vm of
  Just (PendingRead tbuf pbuf st) ->
    withResult {vmPending = Nothing}
    where
      hdr = vmHeader vm
      typedTerminator
        | terminator == 13 = T.empty
        | otherwise =
            maybe T.empty T.singleton (zsciiToCharInStory (vmMemory vm) hdr terminator)
      echoed
        | transcriptOn vm = emitTranscript (input <> typedTerminator <> "\n") vm
        | otherwise = vm
      mem = vmMemory echoed
      line = enteredLine hdr mem tbuf input
      withText = writeTextBuffer mem hdr tbuf line
      written
        | zVersion hdr >= 5 && pbuf == 0 = withText
        | otherwise = writeParseBuffer withText hdr (readDictionary withText hdr) pbuf 0 line
      withMemory = echoed {vmMemory = written}
      withResult = maybe withMemory (\var -> writeVar var terminator withMemory) st
  _ -> error "Grue.Interp.provideInput: no read is pending"

enteredLine :: Header -> Memory -> Int -> Text -> Text
enteredLine hdr mem tbuf input
  | zVersion hdr >= 5 = existing <> typed
  | otherwise = typed
  where
    maxLetters = fromIntegral (peekByte mem tbuf)
    existingCount
      | zVersion hdr >= 5 = min maxLetters (fromIntegral (peekByte mem (tbuf + 1)))
      | otherwise = 0
    existing =
      T.pack $
        mapMaybe
          (zsciiToCharInStory mem hdr . fromIntegral . peekByte mem)
          [tbuf + 2 + i | i <- [0 .. existingCount - 1]]
    typed = T.map toLower (T.take (maxLetters - existingCount) input)

writeTextBuffer :: Memory -> Header -> Int -> Text -> Memory
writeTextBuffer mem hdr tbuf line
  | zVersion hdr >= 5 =
      foldr
        (\(i, c) -> pokeByte (tbuf + 2 + i) (fromIntegral c))
        (pokeByte (tbuf + 1) (fromIntegral (length codes)) mem)
        (zip [0 ..] codes)
  | otherwise =
      pokeByte (tbuf + 1 + length codes) 0 textWrites
  where
    codes = mapMaybe (charToZsciiInStory mem hdr) (T.unpack line)
    textWrites =
      foldr
        (\(i, c) -> pokeByte (tbuf + 1 + i) (fromIntegral c))
        mem
        (zip [0 ..] codes)

readTextBuffer :: Memory -> Header -> Int -> Text
readTextBuffer mem hdr tbuf
  | zVersion hdr >= 5 =
      T.pack $
        mapMaybe
          (zsciiToCharInStory mem hdr . fromIntegral . peekByte mem)
          [tbuf + 2 + i | i <- [0 .. count - 1]]
  | otherwise =
      T.pack (go (tbuf + 1))
  where
    count = fromIntegral (peekByte mem (tbuf + 1))
    go addr
      | peekByte mem addr == 0 = []
      | otherwise =
          maybe id (:) (zsciiToCharInStory mem hdr (fromIntegral (peekByte mem addr))) (go (addr + 1))

writeParseBuffer :: Memory -> Header -> Dictionary -> Int -> Word16 -> Text -> Memory
writeParseBuffer mem hdr dict pbuf flag line = counted
  where
    tokens = take (fromIntegral (peekByte mem pbuf)) (tokenize dict line)
    offsetBase = if zVersion hdr >= 5 then 2 else 1
    entry i (pos, word) m
      | flag /= 0 && isNothing found = m
      | otherwise =
          pokeByte (base + 3) (fromIntegral (pos + offsetBase))
            . pokeByte (base + 2) (fromIntegral (T.length word))
            . pokeWord base (fromIntegral (fromMaybe 0 found))
            $ m
      where
        base = pbuf + 2 + 4 * i
        found = lookupWord mem hdr dict word
    counted =
      pokeByte (pbuf + 1) (fromIntegral (length tokens)) $
        foldr (uncurry entry) mem (zip [0 ..] tokens)

terminatorTable :: Memory -> Header -> [Word16]
terminatorTable mem hdr
  | zVersion hdr < 5 = []
  | terminatingCharsAddr hdr == 0 = []
  | otherwise = go (terminatingCharsAddr hdr)
  where
    go addr = case peekByte mem addr of
      0 -> []
      code -> fromIntegral code : go (addr + 1)

-- | Complete a pending @read_char@ by storing the ZSCII code of the
-- keypress in the instruction's store variable.
provideChar :: Word16 -> VM -> VM
provideChar code vm = case vmPending vm of
  Just (PendingReadChar var) ->
    writeVar var code vm {vmPending = Nothing}
  _ -> error "Grue.Interp.provideChar: no read_char is pending"

-- | What the status line should currently show.
data StatusLine = StatusLine
  { statusRoom :: Text
  -- ^ The short name of the object in the first global variable,
  -- conventionally the current room.
  , statusRight :: RightStatus
  }
  deriving (Eq, Show)

-- | The right-hand side of the status line: score and turn count, or
-- the time of day for a "time game".
data RightStatus
  = ScoreMoves Int Int
  | HoursMins Int Int
  deriving (Eq, Show)

-- | Compute the current status line from the machine state.
statusLine :: VM -> StatusLine
statusLine vm = StatusLine room right
  where
    mem = vmMemory vm
    hdr = vmHeader vm
    global n = peekVar (16 + n) vm
    room = Obj.shortName mem hdr (fromIntegral (global 0))
    timeGame = testBit (peekByte mem 0x01) 1
    right
      | timeGame = HoursMins (fromIntegral (global 1)) (fromIntegral (global 2))
      | otherwise = ScoreMoves (signed (global 1)) (fromIntegral (global 2))
