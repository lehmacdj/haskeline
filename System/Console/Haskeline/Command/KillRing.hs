module System.Console.Haskeline.Command.KillRing where

import System.Console.Haskeline.LineState
import System.Console.Haskeline.Command
import System.Console.Haskeline.Monads
import System.Console.Haskeline.Command.Undo
import Control.Monad
import Data.IORef

-- standard trick for a purely functional queue:
data Stack a = Stack [a] [a]
                deriving Show

emptyStack :: Stack a
emptyStack = Stack [] []

peek :: Stack a -> Maybe a
peek (Stack [] []) = Nothing
peek (Stack (x:_) _) = Just x
peek (Stack [] ys) = peek (Stack (reverse ys) [])

rotate :: Stack a -> Stack a
rotate s@(Stack [] []) = s
rotate (Stack (x:xs) ys) = Stack xs (x:ys)
rotate (Stack [] ys) = rotate (Stack (reverse ys) [])

push :: a -> Stack a -> Stack a
push x (Stack xs ys) = Stack (x:xs) ys

-- | What was killed, and whether it is whole lines (vi's dd, yy, cc and the
-- like, added in this fork, see FORK.md), which vi puts back as lines.
data Killed = Killed {killedText :: [Grapheme], killedLines :: Bool}

type KillRing = Stack Killed

runKillRing :: MonadIO m => ReaderT (IORef KillRing) m a -> m a
runKillRing act = do
    ringRef <- liftIO $ newIORef emptyStack
    runReaderT act ringRef


pasteCommand :: (Save s, MonadState KillRing m, MonadState Undo m)
            => (Killed -> s -> s) -> Command m (ArgMode s) s
pasteCommand use = \s -> do
    ms <- liftM peek get
    case ms of
        Nothing -> return $ argState s
        Just p -> do
            modify $ saveToUndo $ argState s
            setState $ applyArg (use p) s

deleteFromDiff' :: InsertMode -> InsertMode -> ([Grapheme],InsertMode)
deleteFromDiff' (IMode xs1 ys1) (IMode xs2 ys2)
    | posChange >= 0 = (take posChange ys1, IMode xs1 ys2)
    | otherwise = (take (negate posChange) ys2 ,IMode xs2 ys1)
  where
    posChange = length xs2 - length xs1

killFromHelper :: (MonadState KillRing m, MonadState Undo m,
                        Save s, Save t)
                => KillHelper -> Command m s t
killFromHelper helper = killFromArgHelper helper . startArg 0

-- | A kill that finds nothing to kill (vi's x on an empty line, dj on the
-- last line) leaves the line, the kill ring and undo as they were (this
-- fork).
killFromArgHelper :: (MonadState KillRing m, MonadState Undo m, Save s, Save t)
                => KillHelper -> Command m (ArgMode s) t
killFromArgHelper helper = \oldS ->
    case applyArgHelper helper (fmap save oldS) of
        Nothing -> setState (restore (save oldS))
        Just (killed,newIM) -> do
            modify (saveToUndo oldS)
            modify (push killed)
            setState (restore newIM)

copyFromArgHelper :: (MonadState KillRing m, Save s)
                => KillHelper -> Command m (ArgMode s) s
copyFromArgHelper helper = \oldS -> do
    mapM_ (modify . push . fst) (applyArgHelper helper (fmap save oldS))
    setState (argState oldS)


data KillHelper = SimpleMove (InsertMode -> InsertMode)
                 | GenericKill (InsertMode -> ([Grapheme],InsertMode))
        -- a generic kill gives more flexibility, but isn't repeatable.
        -- for example: %
                 | KillLines Bool LineTarget
        -- whole lines, from the cursor's line to the target line, leaving
        -- an empty line in their place with True (this fork)

-- | The line a count (0 when none was typed) goes to, from the cursor's
-- line and the last line; Nothing when there is no such line.
type LineTarget = Int -> Int -> Int -> Maybe Int

applyArgHelper :: KillHelper -> ArgMode InsertMode -> Maybe (Killed,InsertMode)
applyArgHelper (SimpleMove move) im
    = case deleteFromDiff' (argState im) (applyArg move im) of
        ([], _) -> Nothing
        killed -> Just (chars killed)
applyArgHelper (GenericKill act) im = Just $ chars $ act (argState im)
applyArgHelper (KillLines leaveEmpty target) am = do
    let (ls, current) = textLines (argState am)
    line <- target (arg am) current (length ls - 1)
    let (gs, im) = deleteLines leaveEmpty (min current line) (max current line)
                                (argState am)
    return (Killed gs True, im)

chars :: ([Grapheme],InsertMode) -> (Killed,InsertMode)
chars (gs,im) = (Killed gs False, im)
