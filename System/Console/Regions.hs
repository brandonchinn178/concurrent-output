{-# LANGUAGE BangPatterns, TupleSections #-}

-- | 
-- Copyright: 2013 Joey Hess <id@joeyh.name>
-- License: BSD-2-clause
-- 
-- Console regions are displayed near the bottom of the console, and can be
-- updated concurrently by threads. Any other output displayed using
-- `outputConcurrent` and `createProcessConcurrent`
-- will scroll up above the open console regions.
--
-- For example, this program:
--
-- > import Control.Concurrent.Async
-- > import Control.Concurrent
-- > import System.Console.Concurrent
-- > import System.Console.Regions
-- > 
-- > main = displayConsoleRegions $ do
-- > 	mapConcurrently download [1..5] `concurrently` mapM_ message [1..10]
-- > 
-- > message :: Int -> IO ()
-- > message n = do
-- > 	threadDelay 500000
-- > 	outputConcurrent ("Message " ++ show n ++ "\n")
-- > 
-- > download :: Int -> IO ()
-- > download n = withConsoleRegion ConsoleLine $ \r -> do
-- > 	setConsoleRegion r basemsg
-- > 	go n r
-- >   where
-- > 	basemsg = "Download " ++ show n
-- >	go c r
-- >		| c < 1 = finishConsoleRegion r (basemsg ++ " done!\n")
-- > 		| otherwise = do
-- > 			threadDelay 1000000
-- > 			appendConsoleRegion r " ... "
-- > 			go (c-1) r
--
-- Will display like this:
--
-- > Message 1
-- > Message 2
-- > Download 1 ...
-- > Download 2 ...
-- > Download 3 ...
--
-- Once the 1st download has finished, and another message has displayed,
-- the console will update like this:
--
-- > Message 1
-- > Message 2
-- > Download 1 done!
-- > Message 3
-- > Download 2 ... ...
-- > Download 3 ... ...

module System.Console.Regions (
	displayConsoleRegions,
	ConsoleRegion(..),
	ConsoleRegionHandle,
	withConsoleRegion,
	openConsoleRegion,
	openConsoleRegionSTM,
	closeConsoleRegion,
	closeConsoleRegionSTM,
	setConsoleRegion,
	setConsoleRegionSTM,
	appendConsoleRegion,
	appendConsoleRegionSTM,
	finishConsoleRegion,
) where

import Data.Monoid
import Data.Maybe
import Data.List
import Control.Monad
import Control.Applicative
import Control.Monad.IO.Class (liftIO, MonadIO)
import Control.Concurrent.STM
import Control.Concurrent.STM.TSem
import Control.Concurrent.Async
import System.Console.ANSI
import System.IO
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as B

import System.Console.Concurrent
import Utility.Monad
import Utility.Exception

-- | A region of the console that can be outputted to.
data ConsoleRegion
	= ConsoleLine -- ^ one full line of the console
	-- | ConsoleLinePart Int -- ^ part of a line, of a given width
	deriving (Eq, Show)

newtype ConsoleRegionHandle = ConsoleRegionHandle (TVar Region)
	deriving (Eq)

data Region = Region
	{ regionActive :: Bool
	, regionContent :: B.ByteString
	, consoleRegion :: ConsoleRegion
	} deriving (Eq, Show)

type RegionList = TMVar [ConsoleRegionHandle]

-- | A shared global list of regions.
{-# NOINLINE regionList #-}
regionList :: RegionList
regionList = unsafePerformIO newEmptyTMVarIO

-- | The RegionList TMVar is left empty when `displayConsoleRegions`
-- is not running.
regionDisplayEnabled :: IO Bool
regionDisplayEnabled = atomically $ not <$> isEmptyTMVar regionList

-- | Sets the value to display within a console region.
--
-- It's up to you to ensure that the values that are displayed fit
-- within their region. Trying to display a line that is longer than
-- the console is wide will result in garbled output. It's fine to
-- embed '\r' within the value to return to the start of the line,
-- or even to include other escape sequences.
setConsoleRegion :: Outputable v => ConsoleRegionHandle -> v -> IO ()
setConsoleRegion v = atomically . setConsoleRegionSTM v

setConsoleRegionSTM :: Outputable v => ConsoleRegionHandle -> v -> STM ()
setConsoleRegionSTM (ConsoleRegionHandle tv) v = do
	r <- readTVar tv
	let !r' = r { regionContent = toOutput v }
	writeTVar tv r'

-- | Appends the value to whatever was already on display within a console
-- region.
appendConsoleRegion :: Outputable v => ConsoleRegionHandle -> v -> IO ()
appendConsoleRegion v = atomically . appendConsoleRegionSTM v

appendConsoleRegionSTM :: Outputable v => ConsoleRegionHandle -> v -> STM ()
appendConsoleRegionSTM (ConsoleRegionHandle tv) v = do
	r <- readTVar tv
	let !c = regionContent r <> toOutput v
	let !r' = r { regionContent = c }
	writeTVar tv r'

-- | Runs the action with a new console region, closing the region when
-- the action finishes or on exception.
withConsoleRegion :: (MonadIO m, MonadMask m) => ConsoleRegion -> m a -> m a
withConsoleRegion r a = bracketIO (openConsoleRegion r) closeConsoleRegion (const a)

-- | Opens a new console region for output.
openConsoleRegion :: ConsoleRegion -> IO ConsoleRegionHandle
openConsoleRegion = atomically . openConsoleRegionSTM

-- | STM version of `openConsoleRegion`. Allows atomically opening multiple
-- regions at the same time, which guarantees they are on adjacent lines.
--
-- > [r1, r2, r3] <- atomically $
-- >	replicateM 3 (openConsoleRegionSTM ConsoleLine)
openConsoleRegionSTM :: ConsoleRegion -> STM ConsoleRegionHandle
openConsoleRegionSTM cr = do
	let r = Region
		{ regionActive = True
		, regionContent = mempty
		, consoleRegion = cr
		}
	h <- ConsoleRegionHandle <$> newTVar r
	v <- tryTakeTMVar regionList
	case v of
		Just l -> do
			putTMVar regionList (h:l)
			return h
		-- displayConsoleRegions is not active, so
		-- it's not put on any list, and won't display
		Nothing -> return h

-- | Closes a console region. Once closed, the region is removed from the
-- display.
closeConsoleRegion :: ConsoleRegionHandle -> IO ()
closeConsoleRegion = atomically . closeConsoleRegionSTM

closeConsoleRegionSTM :: ConsoleRegionHandle -> STM ()
closeConsoleRegionSTM h@(ConsoleRegionHandle tv) = do
	removeHandle h
	r <- readTVar tv
	let !r' = r { regionActive = False }
	writeTVar tv r'

removeHandle :: ConsoleRegionHandle -> STM ()
removeHandle h = do
	v <- tryTakeTMVar regionList
	case v of
		Just l ->
			let !l' = filter (/= h) l
			in putTMVar regionList l'
		_ -> return ()

-- | Closes the console region and displays the passed value in the
-- scrolling area above the active console regions.
finishConsoleRegion :: Outputable v => ConsoleRegionHandle -> v -> IO ()
finishConsoleRegion h@(ConsoleRegionHandle tv) v = do
	let output = toOutput v
	displayimmediate <- atomically $ do
		r <- readTVar tv
		let !r' = r { regionContent = output, regionActive = False }
		writeTVar tv r'
		l <- fromMaybe [] <$> tryReadTMVar regionList
		return $ not (regionActive r) || h `notElem` l
	-- If the console region was not active, or is not in the region
	-- list, the displayThread won't handle displaying the output,
	-- so do so now.
	when displayimmediate $ 
		outputConcurrent output

-- | Handles all display for the other functions in this module.
--
-- Note that this uses `lockOutput`, so it takes over all output to the
-- console while the passed IO action is running. As well as displaying
-- the console regions, this handles display of anything buffered by
-- `outputConcurrent` and `createProcessConcurrent`.
--
-- When standard output is not an ANSI capable terminal,
-- console regions are not displayed.
displayConsoleRegions :: (MonadIO m, MonadMask m) => m a -> m a
displayConsoleRegions a = ifM (liftIO regionDisplayEnabled)
	( a -- displayConsoleRegions is already running
	, lockOutput $ bracket setup cleanup (const a)
	)
  where
	setup = liftIO $ do
		atomically $ putTMVar regionList []
		endsignal <- atomically $ do
			s <- newTSem 1
			waitTSem s
			return s
		isterm <- liftIO $ hSupportsANSI stdout
		da <- async $ displayThread isterm endsignal
		return (da, endsignal)
	cleanup (da, endsignal) = liftIO $ do
		atomically $ signalTSem endsignal
		void $ wait da
		atomically $ takeTMVar regionList

data DisplayChange
	= BufferChange OutputBuffer
	| RegionChange RegionSnapshot
	| EndSignal ()

displayThread :: Bool -> TSem -> IO ()
displayThread isterm endsignal = go ([], [])
  where
	go (orighandles, origregions) = do
		change <- atomically $
			(RegionChange <$> regionWaiter (orighandles, origregions))
				`orElse`
			(RegionChange <$> regionListWaiter orighandles)
				`orElse`
			(BufferChange <$> outputBufferWaiter)
				`orElse`
			(EndSignal <$> waitTSem endsignal)
		case change of
			RegionChange (handles, regions) ->
				go =<< changedRegions
					(orighandles, origregions)
					(handles, regions)
			BufferChange buffer -> do
				inAreaAbove origregions $
					emitOutputBuffer stdout buffer
				go (orighandles, origregions)
			EndSignal () -> return ()

readRegions :: [ConsoleRegionHandle] -> STM [Region]
readRegions = mapM (\(ConsoleRegionHandle h) -> readTVar h)

-- Wait for any changes to the region list, eg adding or removing a handle.
regionListWaiter :: [ConsoleRegionHandle] -> STM RegionSnapshot
regionListWaiter orighandles = do
	handles <- readTMVar regionList
	if handles == orighandles
		then retry
		else (handles,) <$> readRegions handles
		
-- Wait for any changes to any of the regions currently in the region list.
regionWaiter :: ([ConsoleRegionHandle], [Region]) -> STM RegionSnapshot
regionWaiter (orighandles, origregions) = do
	rs <- readRegions orighandles
	if rs == origregions
		then retry
		else return (orighandles, rs)

type RegionSnapshot = ([ConsoleRegionHandle], [Region])

-- This is not an optimal screen update like curses can do, but it's
-- pretty efficient, most of the time! The only particularly
-- expensive part is removing a region, which typically reorders
-- the regions and so requires redrawing them all.
changedRegions :: RegionSnapshot -> RegionSnapshot -> IO RegionSnapshot
changedRegions (_orighandles, origregions) (handles, regions)
	-- XXX this is not quite right; closed regions are also inactive,
	-- so are handled here and not in the "otherwise" case below.
	-- Also, it's possible for a single refresh to have both closed
	-- some region, and inactivated a different region, and so 
	-- need to perform a combination of the 2 things to update the
	-- display..
	| not (null inactiveregions) = do
		-- Some regions became inactive; display them above the
		-- active regions in the scrolling area.
		atomically $ mapM_ removeHandle inactivehandles
		diffUpdate origregions (activeregions ++ inactiveregions)
		done
	| delta == 0 = do
		-- The total number of regions is unchanged, so update
		-- whichever ones have changed, and leave the rest as-is.
		diffUpdate origregions activeregions
		done
	| delta > 0 = do
		-- Added more regions, so output each, with a
		-- newline, thus scrolling the old regions up
		-- the screen. (We can do this, because the cursor
		-- is left below the first region.)
		let newregions = reverse (take delta activeregions)
		displayRegions newregions
		hFlush stdout
		-- Some existing regions may have also changed..
		let scrolledregions = newregions ++ origregions
		diffUpdate scrolledregions activeregions
		done
	| otherwise = do
		-- Some regions were removed. Move up that many lines,
		-- clearing each line, and update any changed regions.
		replicateM_ (abs delta) $ do
			cursorUpLine 1
			clearLine
		diffUpdate (drop (abs delta) origregions) activeregions
		done
  where
	(active, inactive) = partition (regionActive . snd) (zip handles regions)
	(activehandles, activeregions) = unzip active
	(inactivehandles, inactiveregions) = unzip inactive
	delta = length activeregions - length origregions
	done = return (activehandles, activeregions)

-- TODO Rather than writing the whole text of a region, find
-- a more efficient update, reusing parts of the old content of the region.
diffUpdate :: [Region] -> [Region] -> IO ()
diffUpdate origregions regions = updateRegions (zip regions changed)
  where
	changed = map (uncurry (/=)) (zip regions origregions) ++ repeat True

-- Displays regions that are paired with True, and skips over the rest.
-- Cursor is assumed to be just below the line of the first region at the
-- beginning, and is put back there at the end.
updateRegions :: [(Region, Bool)] -> IO ()
updateRegions l
	| null l' = noop
	| otherwise = do
		forM_ l' $ \(r, offset) -> do
			cursorUpLine offset
			clearLine
			B.hPut stdout (regionContent r)
			hFlush stdout
		cursorDownLine (sum (map snd l'))
		setCursorColumn 0
		hFlush stdout
  where
	l' = changeOffsets l 1 []

changeOffsets :: [(r, Bool)] -> Int -> [(r, Int)] -> [(r, Int)]
changeOffsets [] _ c = reverse c
changeOffsets ((r, changed):rs) n c
	| changed = changeOffsets rs 1 ((r, n):c)
	| otherwise = changeOffsets rs (succ n) c

-- Move cursor up past the regions, performs some output there,
-- and then redraw all the regions below.
inAreaAbove :: [Region] -> IO () -> IO ()
inAreaAbove regions outputter = do
	unless (null regions) $
		cursorUpLine (length regions)
	clearFromCursorToScreenEnd
	outputter
	setCursorColumn 0 -- just in case the output lacked a newline
	displayRegions (reverse regions)
	hFlush stdout

displayRegions :: [Region] -> IO ()
displayRegions = mapM_ $ \r -> do
	B.hPut stdout (regionContent r)
	putChar '\n'
