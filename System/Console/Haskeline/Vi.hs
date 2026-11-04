#if __GLASGOW_HASKELL__ < 802
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
#endif
module System.Console.Haskeline.Vi where

import System.Console.Haskeline.Command
import System.Console.Haskeline.Monads
import System.Console.Haskeline.Key
import System.Console.Haskeline.Command.Completion
import System.Console.Haskeline.Command.Editor
import System.Console.Haskeline.Command.History
import System.Console.Haskeline.Command.KillRing
import System.Console.Haskeline.Command.Undo
import System.Console.Haskeline.LineState
import System.Console.Haskeline.InputT

import Data.Char
import Control.Monad(liftM)
import Control.Monad.Catch (MonadMask)

type EitherMode = Either CommandMode InsertMode

type SavedCommand m = Command (ViT m) (ArgMode CommandMode) EitherMode

data ViState m = ViState { 
            lastCommand :: SavedCommand m,
            lastSearch :: [Grapheme]
         }

emptyViState :: Monad m => ViState m
emptyViState = ViState {
            lastCommand = return . Left . argState,
            lastSearch = []
        }

type ViT m = StateT (ViState m) (InputCmdT m)

type InputCmd s t = forall m . (MonadIO m, MonadMask m) => Command (ViT m) s t
type InputKeyCmd s t = forall m . (MonadIO m, MonadMask m) => KeyCommand (ViT m) s t

viKeyCommands :: InputKeyCmd InsertMode (Maybe String)
viKeyCommands = choiceCmd [
                simpleChar '\n' +> finish
                , ctrlChar 'd' +> eofIfEmpty
                , simpleInsertions >+> viCommands
                , simpleChar '\ESC' +> change enterCommandMode
                    >|> viCommandActions
                -- escape and return typed quickly arrive together, read as
                -- meta-return (this fork, see FORK.md)
                , choiceCmd [k +> change enterCommandMode >|> finish
                            | k <- metaReturns]
                ]

viCommands :: InputCmd InsertMode (Maybe String)
viCommands = keyCommand viKeyCommands

simpleInsertions :: InputKeyCmd InsertMode InsertMode
simpleInsertions = choiceCmd
                [  simpleKey LeftKey +> change goLeft 
                   , simpleKey RightKey +> change goRight
                   , simpleKey Backspace +> change deletePrev 
                   , simpleKey Delete +> change deleteNext 
                   , simpleKey Home +> change lineStart
                   , simpleKey End +> change lineEnd
                   , insertChars
                   , ctrlChar 'l' +> clearScreenCmd
                   , ctrlChar 'g' +> editInEditor saveForUndo
                   , simpleKey UpKey +> lineUpOr historyBack
                   , simpleKey DownKey +> lineDownOr historyForward
                   , shiftReturnCmd
                   , simpleKey SearchReverse +> searchForPrefix Reverse
                   , simpleKey SearchForward +> searchForPrefix Forward
                   , searchHistory
                   , simpleKey KillLine +> killFromHelper (SimpleMove lineStart)
                   , ctrlChar 'w' +> killFromHelper wordErase
                   , completionCmd (simpleChar '\t')
                   ]

insertChars :: InputKeyCmd InsertMode InsertMode
insertChars = useChar $ loop []
    where
        loop ds d = change (insertChar d) >|> keyChoiceCmd [
                        useChar $ loop (d:ds)
                        , withoutConsuming (storeCharInsertion (reverse ds))
                        ]
        storeCharInsertion s = storeLastCmd $ change (applyArg 
                                                        $ withCommandMode $ insertString s)
                                                >|> return . Left

-- If we receive a ^D and the line is empty, return Nothing
-- otherwise, act like '\n' (mimicking how Readline behaves)
eofIfEmpty :: (Monad m, Save s, Result s) => Command m s (Maybe String)
eofIfEmpty s
    | save s == emptyIM = return Nothing
    | otherwise = finish s

viCommandActions :: InputCmd CommandMode (Maybe String)
viCommandActions = keyChoiceCmd [
                    simpleChar '\n' +> finish
                    , ctrlChar 'd' +> eofIfEmpty
                    , simpleCmdActions >+> viCommandActions
                    , exitingCommands >+> viCommands
                    , repeatedCommands >+> chooseEitherMode
                    ]
    where
        chooseEitherMode :: InputCmd EitherMode (Maybe String)
        chooseEitherMode (Left cm) = viCommandActions cm
        chooseEitherMode (Right im) = viCommands im

exitingCommands :: InputKeyCmd CommandMode InsertMode
exitingCommands =  choiceCmd [ 
                      simpleChar 'i' +> change insertFromCommandMode
                    , simpleChar 'I' +> change (lineStart . insertFromCommandMode)
                    , simpleKey Home +> change (lineStart . insertFromCommandMode)
                    , simpleChar 'a' +> change appendFromCommandMode
                    , simpleChar 'A' +> change (lineEnd . insertFromCommandMode)
                    , simpleKey End +> change (lineEnd . insertFromCommandMode)
                    , simpleChar 's' +> change (withinLine deleteNext . insertFromCommandMode)
                    , simpleChar 'S' +> noArg >|> killAndStoreI (KillLines True countedLines)
                    , simpleChar 'C' +> noArg >|> killAndStoreI (SimpleMove lineEnd)
                    , simpleChar 'o' +> saveForUndo >|> change (openLine 1)
                    , simpleChar 'O' +> saveForUndo >|> change (openLine 0)
                    ]
    where
        -- an empty line below or above the cursor's (this fork)
        openLine below cm = let im = insertFromCommandMode cm
                            in insertLines (snd (textLines im) + below) [] im

-- | The start and end of the cursor's line (this fork, see FORK.md).
lineStart, lineEnd :: InsertMode -> InsertMode
lineStart = withinLine moveToStart
lineEnd = withinLine moveToEnd

simpleCmdActions :: InputKeyCmd CommandMode CommandMode
simpleCmdActions = choiceCmd [ 
                    simpleChar '\ESC' +> change id -- helps break out of loops
                    , simpleChar 'r'   +> replaceOnce 
                    , simpleChar 'R'   +> replaceLoop
                    , simpleChar 'D' +> noArg >|> killAndStoreCmd (SimpleMove lineEnd)
                    , ctrlChar 'l' +> clearScreenCmd
                    , ctrlChar 'g' +> editInEditor saveForUndo
                    , simpleChar 'u' +> commandUndo
                    , ctrlChar 'r' +> commandRedo
                    -- vi-mode quirk: history is put at the start of the line.
                    -- in this fork (see FORK.md) they move between the
                    -- lines of a line with newlines first
                    , simpleChar 'j' +> lineDownOr (historyForward >|> change moveToStart)
                    , simpleChar 'k' +> lineUpOr (historyBack >|> change moveToStart)
                    , simpleKey DownKey +> lineDownOr (historyForward  >|> change moveToStart)
                    , simpleKey UpKey +> lineUpOr (historyBack >|> change moveToStart)
                    , simpleChar '/' +> viEnterSearch '/' Reverse
                    , simpleChar '?' +> viEnterSearch '?' Forward
                    , simpleChar 'n' +> viSearchHist Reverse []
                    , simpleChar 'N' +> viSearchHist Forward []
                    , simpleKey KillLine +> noArg >|> killAndStoreCmd (SimpleMove lineStart)
                    ]

replaceOnce :: InputCmd CommandMode CommandMode
replaceOnce = try $ changeFromChar replaceChar

repeatedCommands :: InputKeyCmd CommandMode EitherMode
repeatedCommands = choiceCmd [argumented, doBefore noArg repeatableCommands]
    where
        start = foreachDigit startArg ['1'..'9']
        addDigit = foreachDigit addNum ['0'..'9']
        argumented = start >+> loop
        loop = keyChoiceCmd [addDigit >+> loop
                            , repeatableCommands
                            -- if no match, bail out.
                            , withoutConsuming (change argState) >+> return . Left
                            ]

pureMovements :: InputKeyCmd (ArgMode CommandMode) CommandMode
pureMovements = choiceCmd $ charMovements ++ lineMovements
                            ++ map mkSimpleCommand movements
    where
        charMovements = [ charMovement 'f' $ \c -> findOnLine goRightUntil $ overChar (==c)
                        , charMovement 'F' $ \c -> findOnLine goLeftUntil $ overChar (==c)
                        , charMovement 't' $ \c -> findOnLine goRightUntil $ beforeChar (==c)
                        , charMovement 'T' $ \c -> findOnLine goLeftUntil $ afterChar (==c)
                        ]
        lineMovements = [ simpleChar 'G' +> change (toLine toLastLine)
                        , simpleChar 'g' +> keyChoiceCmd [
                                simpleChar 'g' +> change (toLine toFirstLine)
                                , withoutConsuming (change argState)
                                ]
                        ]
        mkSimpleCommand (k,move) = k +> change (applyCmdArg move)
        charMovement c move = simpleChar c +> keyChoiceCmd [
                                        useChar (change . applyCmdArg . move)
                                        , withoutConsuming (change argState)
                                        ]

useMovementsForKill :: Command m s t -> (KillHelper -> Command m s t) -> KeyCommand m s t
useMovementsForKill alternate useHelper = choiceCmd $
            specialCases
            ++ map (\(k,move) -> k +> useHelper (SimpleMove move)) movements
    where
        specialCases = [ simpleChar 'e' +> useHelper (SimpleMove goToWordDelEnd)
                       , simpleChar 'E' +> useHelper (SimpleMove goToBigWordDelEnd)
                       , simpleChar '%' +> useHelper (GenericKill deleteMatchingBrace)
                       -- as in vi, dw at the end of a line keeps the newline
                       -- (this fork)
                       , simpleChar 'w' +> useHelper (SimpleMove (stopAtNewline wordRight))
                       , simpleChar 'W' +> useHelper (SimpleMove (stopAtNewline bigWordRight))
                       -- whole lines (this fork)
                       , simpleChar 'j' +> useHelper (KillLines False toLineBelow)
                       , simpleChar 'k' +> useHelper (KillLines False toLineAbove)
                       , simpleChar 'G' +> useHelper (KillLines False toLastLine)
                       , simpleChar 'g' +> keyChoiceCmd [
                                simpleChar 'g' +> useHelper (KillLines False toFirstLine)
                                , withoutConsuming alternate]
                       -- Note 't' and 'f' behave differently than in pureMovements.
                       , charMovement 'f' $ \c -> findOnLine goRightUntil $ afterChar (==c)
                       , charMovement 'F' $ \c -> findOnLine goLeftUntil $ overChar (==c)
                       , charMovement 't' $ \c -> findOnLine goRightUntil $ overChar (==c)
                       , charMovement 'T' $ \c -> findOnLine goLeftUntil $ afterChar (==c)
                       ]
        charMovement c move = simpleChar c +> keyChoiceCmd [
                                    useChar (useHelper . SimpleMove . move)
                                    , withoutConsuming alternate]


-- | f, F, t and T look on the cursor's line only, and stay where they are
-- when the character isn't there (this fork, see FORK.md).
findOnLine :: ((InsertMode -> Bool) -> InsertMode -> InsertMode)
                -> (InsertMode -> Bool) -> InsertMode -> InsertMode
findOnLine search found = withinLine $ \im ->
    let im' = search found im
    in if found im' then im' else im

-- | Go to a line, on its first non-blank (this fork, see FORK.md).
toLine :: LineTarget -> ArgMode CommandMode -> CommandMode
toLine target am = maybe cm (\l -> enterCommandModeRight (atLine l ls))
                        (target (arg am) current (length ls - 1))
  where
    cm = argState am
    (ls, current) = textLines (insertFromCommandMode cm)

-- | The lines dd, yy, cc and S take; the line below or above for j and k,
-- the last line or a line by number for G, and the first line or a line by
-- number for gg (this fork, see FORK.md).
countedLines, toLineBelow, toLineAbove, toLastLine, toFirstLine :: LineTarget
countedLines n current final = Just $ min final (current + max 1 n - 1)
toLineBelow n current final
    | current < final = Just $ min final (current + max 1 n)
    | otherwise = Nothing
toLineAbove n current _
    | current > 0 = Just $ max 0 (current - max 1 n)
    | otherwise = Nothing
toLastLine 0 _ final = Just final
toLastLine n _ final = Just $ min final (n - 1)
toFirstLine 0 _ _ = Just 0
toFirstLine n _ final = Just $ min final (n - 1)

repeatableCommands :: InputKeyCmd (ArgMode CommandMode) EitherMode
repeatableCommands = choiceCmd
                        [ repeatableCmdToIMode
                        , repeatableCmdMode >+> return . Left
                        , simpleChar '.' +> saveForUndo >|> runLastCommand
                        ]
    where
        runLastCommand s = liftM lastCommand get >>= ($ s)

repeatableCmdMode :: InputKeyCmd (ArgMode CommandMode) CommandMode
repeatableCmdMode = choiceCmd
                    -- x and X kill, as dl and dh (this fork)
                    [ simpleChar 'x' +> killAndStoreCmd (SimpleMove (withinLine goRight))
                    , simpleChar 'X' +> killAndStoreCmd (SimpleMove (withinLine goLeft))
                    , simpleChar '~' +> repeatableChange (withinLine goRight . flipCase)
                    , simpleChar 'J' +> storedCmdAction (saveForUndo >|> change joinLines')
                    , simpleChar 'p' +> storedCmdAction (pasteCommand pasteAfter)
                    , simpleChar 'P' +> storedCmdAction (pasteCommand pasteBefore)
                    , simpleChar 'd' +> deletionCmd
                    , simpleChar 'y' +> yankCommand
                    , ctrlChar 'w' +> killAndStoreCmd wordErase
                    , pureMovements
                    ]
    where
        repeatableChange f = storedCmdAction (saveForUndo >|> change (applyCmdArg f))
        -- J joins as many lines as its count, two at least (this fork)
        joinLines' am = withCommandMode
                            (\im -> iterate joinLine im !! max 1 (arg am - 1))
                            (argState am)

flipCase :: InsertMode -> InsertMode
flipCase (IMode xs (y:ys)) = IMode xs (modifyBaseChar flipCaseG y : ys)
    where
        flipCaseG c | isLower c = toUpper c
                    | otherwise = toLower c
flipCase im = im

-- | Whole lines go in below or above the cursor's line (this fork, see
-- FORK.md).
pasteAfter, pasteBefore :: Killed -> CommandMode -> CommandMode
pasteAfter (Killed gs True) = withCommandMode $ \im ->
                                insertLines (snd (textLines im) + 1) gs im
pasteAfter (Killed gs False) = pasteGraphemesAfter gs
pasteBefore (Killed gs True) = withCommandMode $ \im ->
                                insertLines (snd (textLines im)) gs im
pasteBefore (Killed gs False) = pasteGraphemesBefore gs

repeatableCmdToIMode :: InputKeyCmd (ArgMode CommandMode) EitherMode
repeatableCmdToIMode = simpleChar 'c' +> deletionToInsertCmd

deletionCmd :: InputCmd (ArgMode CommandMode) CommandMode
deletionCmd = keyChoiceCmd
                    [ reinputArg >+> deletionCmd
                    , simpleChar 'd' +> killAndStoreCmd (KillLines False countedLines)
                    , useMovementsForKill (change argState) killAndStoreCmd
                    , withoutConsuming (change argState)
                    ]

deletionToInsertCmd :: InputCmd (ArgMode CommandMode) EitherMode
deletionToInsertCmd = keyChoiceCmd
        [ reinputArg >+> deletionToInsertCmd
        , simpleChar 'c' +> killAndStoreIE (KillLines True countedLines)
        -- vim, for whatever reason, treats cw same as ce and cW same as cE.
        -- readline does this too, so we should also.
        , simpleChar 'w' +> killAndStoreIE (SimpleMove goToWordDelEnd)
        , simpleChar 'W' +> killAndStoreIE (SimpleMove goToBigWordDelEnd)
        , useMovementsForKill (liftM Left . change argState)
                                (killAndStoreIE . changingLines)
        , withoutConsuming (return . Left . argState)
        ]


yankCommand :: InputCmd (ArgMode CommandMode) CommandMode
yankCommand = keyChoiceCmd
                [ reinputArg >+> yankCommand
                , simpleChar 'y' +> copyAndStore (KillLines False countedLines)
                , useMovementsForKill (change argState) copyAndStore
                , withoutConsuming (change argState)
                ]
    where
        copyAndStore = storedCmdAction . copyFromArgHelper

-- | c leaves an empty line in place of the lines it takes (this fork).
changingLines :: KillHelper -> KillHelper
changingLines (KillLines _ target) = KillLines True target
changingLines helper = helper

reinputArg :: LineState s => InputKeyCmd (ArgMode s) (ArgMode s)
reinputArg = foreachDigit restartArg ['1'..'9'] >+> loop
  where
    restartArg n = startArg n . argState
    loop = keyChoiceCmd
            [ foreachDigit addNum ['0'..'9'] >+> loop
            , withoutConsuming return
            ]

wordRight, bigWordRight :: InsertMode -> InsertMode
wordRight = goRightUntil $ atStart isWordChar .||. atStart isOtherChar
bigWordRight = goRightUntil (atStart isBigWordChar)

goToWordDelEnd, goToBigWordDelEnd :: InsertMode -> InsertMode
goToWordDelEnd = goRightUntil $ atStart (not . isWordChar)
                                    .||. atStart (not . isOtherChar)
goToBigWordDelEnd = goRightUntil $ atStart (not . isBigWordChar)


-- In this fork (see FORK.md) h, l, 0, $ and ^ stay on the cursor's line.
movements :: [(Key,InsertMode -> InsertMode)]
movements = [ (simpleChar 'h', withinLine goLeft)
            , (simpleChar 'l', withinLine goRight)
            , (simpleChar ' ', withinLine goRight)
            , (simpleKey LeftKey, withinLine goLeft)
            , (simpleKey RightKey, withinLine goRight)
            , (simpleChar '0', lineStart)
            , (simpleChar '$', lineEnd)
            , (simpleChar '^', withinLine $ skipRight isSpace . moveToStart)
            , (simpleChar '%', findMatchingBrace)
            ------------------
            -- Word movements
            -- move to the start of the next word
            , (simpleChar 'w', wordRight)
            , (simpleChar 'W', bigWordRight)
            -- move to the beginning of the previous word
            , (simpleChar 'b', goLeftUntil $
                                atStart isWordChar .||. atStart isOtherChar)
            , (simpleChar 'B', goLeftUntil (atStart isBigWordChar))
            -- move to the end of the current word
            , (simpleChar 'e', goRightUntil $
                                atEnd isWordChar .||. atEnd isOtherChar)
            , (simpleChar 'E', goRightUntil (atEnd isBigWordChar))
            ]

{- 
From IEEE 1003.1:
A "bigword" consists of: a maximal sequence of non-blanks preceded and followed by blanks
A "word" consists of either:
 - a maximal sequence of wordChars, delimited at both ends by non-wordchars
 - a maximal sequence of non-blank non-wordchars, delimited at both ends by either blanks
   or a wordchar.
-}            
isBigWordChar, isWordChar, isOtherChar :: Char -> Bool
isBigWordChar = not . isSpace
isWordChar = isAlphaNum .||. (=='_')
isOtherChar = not . (isSpace .||. isWordChar)

(.||.) :: (a -> Bool) -> (a -> Bool) -> a -> Bool
(f .||. g) x = f x || g x

foreachDigit :: (Monad m, LineState t) => (Int -> s -> t) -> [Char] 
                -> KeyCommand m s t
foreachDigit f ds = choiceCmd $ map digitCmd ds
    where digitCmd d = simpleChar d +> change (f (toDigit d))
          toDigit d = fromEnum d - fromEnum '0'


-- This mimics the ctrl-w command in readline's vi mode, which corresponds to
-- the tty's werase character.
wordErase :: KillHelper
wordErase = SimpleMove $ goLeftUntil $ atStart isBigWordChar

------------------
-- Matching braces

findMatchingBrace :: InsertMode -> InsertMode
findMatchingBrace (IMode xs (y:ys))
    | Just b <- matchingRightBrace yc,
      Just ((b':bs),ys') <- scanBraces yc b ys = IMode (bs++[y]++xs) (b':ys')
    | Just b <- matchingLeftBrace yc,
      Just (bs,xs') <- scanBraces yc b xs = IMode xs' (bs ++ [y]++ys)
  where yc = baseChar y
findMatchingBrace im = im

deleteMatchingBrace :: InsertMode -> ([Grapheme],InsertMode)
deleteMatchingBrace (IMode xs (y:ys))
    | Just b <- matchingRightBrace yc,
      Just (bs,ys') <- scanBraces yc b ys = (y : reverse bs, IMode xs ys')
    | Just b <- matchingLeftBrace yc,
      Just (bs,xs') <- scanBraces yc b xs = (bs ++ [y], IMode xs' ys)
  where yc = baseChar y
deleteMatchingBrace im = ([],im)


scanBraces :: Char -> Char -> [Grapheme] -> Maybe ([Grapheme],[Grapheme])
scanBraces c d = scanBraces' (1::Int) []
    where
        scanBraces' 0 bs xs = Just (bs,xs)
        scanBraces' _ _ [] = Nothing
        scanBraces' n bs (x:xs) = scanBraces' m (x:bs) xs
            where m | baseChar x == c = n+1
                    | baseChar x == d = n-1
                    | otherwise = n

matchingRightBrace, matchingLeftBrace :: Char -> Maybe Char 
matchingRightBrace = flip lookup braceList
matchingLeftBrace = flip lookup (map (\(c,d) -> (d,c)) braceList)

braceList :: [(Char,Char)]
braceList = [('(',')'), ('[',']'), ('{','}')]

---------------
-- Replace mode
replaceLoop :: InputCmd CommandMode CommandMode
replaceLoop = saveForUndo >|> change insertFromCommandMode >|> loop
                >|> change enterCommandModeRight
    where
        loop = try (oneReplaceCmd >+> loop)
        oneReplaceCmd = choiceCmd [
                simpleKey LeftKey +> change goLeft
                , simpleKey RightKey +> change goRight
                , changeFromChar replaceCharIM
                ]


---------------------------
-- Saving previous commands

storeLastCmd :: Monad m => SavedCommand m -> Command (ViT m) s s
storeLastCmd act = \s -> do
        modify $ \vs -> vs {lastCommand = act}
        return s

storedAction :: Monad m => SavedCommand m -> SavedCommand m
storedAction act = storeLastCmd act >|> act

storedCmdAction :: Monad m => Command (ViT m) (ArgMode CommandMode) CommandMode
                            -> Command (ViT m) (ArgMode CommandMode) CommandMode
storedCmdAction act = storeLastCmd (liftM Left . act) >|> act

storedIAction :: Monad m => Command (ViT m) (ArgMode CommandMode) InsertMode
                        -> Command (ViT m) (ArgMode CommandMode) InsertMode
storedIAction act = storeLastCmd (liftM Right . act) >|> act

killAndStoreCmd :: MonadIO m => KillHelper -> Command (ViT m) (ArgMode CommandMode) CommandMode
killAndStoreCmd = storedCmdAction . killFromArgHelper

killAndStoreI :: MonadIO m => KillHelper -> Command (ViT m) (ArgMode CommandMode) InsertMode
killAndStoreI = storedIAction . killFromArgHelper

killAndStoreIE :: MonadIO m => KillHelper -> Command (ViT m) (ArgMode CommandMode) EitherMode
killAndStoreIE helper = storedAction (killFromArgHelper helper >|> return . Right)

-- | 0, which counts as 1 but tells G and gg that no count was typed (this
-- fork).
noArg :: Monad m => Command m s (ArgMode s)
noArg = return . startArg 0

-------------------
-- Vi-style searching

data SearchEntry = SearchEntry {
                    entryState :: InsertMode,
                    searchChar :: Char
                    }

searchText :: SearchEntry -> [Grapheme]
searchText SearchEntry {entryState = IMode xs ys} = reverse xs ++ ys

instance LineState SearchEntry where
    beforeCursor prefix se = beforeCursor (prefix ++ stringToGraphemes [searchChar se])
                                (entryState se)
    afterCursor = afterCursor . entryState

viEnterSearch :: Monad m => Char -> Direction
                    -> Command (ViT m) CommandMode CommandMode
viEnterSearch c dir s = setState (SearchEntry emptyIM c) >>= loopEntry
    where
        modifySE f se = se {entryState = f (entryState se)}
        loopEntry = keyChoiceCmd [
                        editEntry >+> loopEntry
                        , simpleChar '\n' +> \se -> 
                            viSearchHist dir (searchText se) s
                        , withoutConsuming (change (const s))
                        ]
        editEntry = choiceCmd [
                        useChar (change . modifySE . insertChar)
                        , simpleKey LeftKey +> change (modifySE goLeft)
                        , simpleKey RightKey +> change (modifySE goRight)
                        , simpleKey Backspace +> change (modifySE deletePrev)
                        , simpleKey Delete +> change (modifySE deleteNext)
                        ] 

viSearchHist :: forall m . Monad m
    => Direction -> [Grapheme] -> Command (ViT m) CommandMode CommandMode
viSearchHist dir toSearch cm = do
    vstate :: ViState m <- get
    let toSearch' = if null toSearch
                        then lastSearch vstate
                        else toSearch
    result <- doSearch False SearchMode {
                                    searchTerm = toSearch',
                                    foundHistory = save cm, -- TODO: not needed
                                    direction = dir}
    case result of
        Left e -> effect e >> setState cm
        Right sm -> do
            put vstate {lastSearch = toSearch'}
            setState (restore (foundHistory sm))
