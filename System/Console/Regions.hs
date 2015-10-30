{-# LANGUAGE BangPatterns, TupleSections #-}

-- | 
-- Copyright: 2013 Joey Hess <id@joeyh.name>
-- License: BSD-2-clause
-- 
-- This builds console regions on top of `System.Console.Concurrent`.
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
-- > main = displayConsoleRegions $
-- > 	mapConcurrently download [1..5]
-- > 		`concurrently`
-- > 	mapConcurrently message [1..5]
-- > 
-- > message :: Int -> IO ()
-- > message n = do
-- > 	threadDelay 700000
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
--
-- As another example, let's run "find" 

module System.Console.Regions (
	displayConsoleRegions,
	ConsoleRegion(..),
	ConsoleRegionHandle,
	setConsoleRegion,
	appendConsoleRegion,
	withConsoleRegion,
	openConsoleRegion,
	closeConsoleRegion,
	finishConsoleRegion,
) where

import System.IO
import Data.Monoid
import Data.Maybe
import Control.Monad
import Control.Monad.IO.Class (liftIO, MonadIO)
import Control.Applicative
import System.IO.Unsafe (unsafePerformIO)
import Control.Concurrent
import Control.Concurrent.STM
import Control.Concurrent.Async
import qualified Data.ByteString as B

import System.Console.Concurrent
import Utility.Monad
import Utility.Exception

-- | A region of the console that can be outputted to.
data ConsoleRegion
	= ConsoleLine -- ^ one full line of the console
	-- | ConsoleLinePart Int -- ^ part of a line, of a given width
	deriving (Eq)

newtype ConsoleRegionHandle = ConsoleRegionHandle (TVar Region)
	deriving (Eq)

data Region = Region
	{ regionActive :: Bool
	, regionContent :: B.ByteString
	, consoleRegion :: ConsoleRegion
	} deriving (Eq)

type RegionList = TMVar [ConsoleRegionHandle]

-- | A shared global list of regions.
{-# NOINLINE globalRegionList #-}
globalRegionList :: MVar RegionList
globalRegionList = unsafePerformIO $ 
	newMVar =<< newEmptyTMVarIO

-- | Gets the global RegionList
getRegionList :: IO RegionList
getRegionList = readMVar globalRegionList

-- | The RegionList TMVar is left empty when `displayConsoleRegions`
-- is not running.
regionDisplayEnabled :: IO Bool
regionDisplayEnabled = not <$> (atomically . isEmptyTMVar =<< getRegionList)

-- | Handles all display for the other functions in this module.
--
-- Note that this uses `lockOutput`, so it takes over all output to the
-- console while the passed IO action is running. As well as displaying
-- the console regions, this handles display of anything buffered by
-- `outputConcurrent` and `createProcessConcurrent`.
--
-- When standard output is not a terminal, console regions are not
-- displayed.
displayConsoleRegions :: (MonadIO m, MonadMask m) => m a -> m a
displayConsoleRegions a = ifM (liftIO regionDisplayEnabled)
	( a
	, lockOutput $ bracket setup cleanup (const a)
	)
  where
	setup = liftIO $ do
		r <- getRegionList
		atomically $ putTMVar r []
		endsignal <- atomically newEmptyTMVar
		bufferwaiter <- mkOutputBufferWaiter
		da <- async (displayThread r bufferwaiter endsignal)
		return (da, endsignal)
	cleanup (da, endsignal) = liftIO $ do
		atomically $ putTMVar endsignal ()
		void $ wait da
		r <- getRegionList
		atomically $ takeTMVar r

-- | Sets the value to display within a console region.
--
-- It's up to you to ensure that the values that are displayed fit
-- within their region. Trying to display a line that is longer than
-- the console is wide will result in garbled output. It's fine to
-- embed '\r' within the value to return to the start of the line,
-- or even to include other escape sequences.
setConsoleRegion :: Outputable v => ConsoleRegionHandle -> v -> IO ()
setConsoleRegion (ConsoleRegionHandle tv) v = atomically $ do
	r <- readTVar tv
	let !r' = r { regionContent = toOutput v }
	writeTVar tv r'

-- | Appends the value to whatever was already on display within a console
-- region.
appendConsoleRegion :: Outputable v => ConsoleRegionHandle -> v -> IO ()
appendConsoleRegion (ConsoleRegionHandle tv) v = atomically $ do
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
openConsoleRegion cr = do
	tv <- getRegionList
	atomically $ do
		let r = Region
			{ regionActive = True
			, regionContent = mempty
			, consoleRegion = cr
			}
		h <- ConsoleRegionHandle <$> newTVar r
		v <- tryReadTMVar tv
		case v of
			Just l -> do
				putTMVar tv (h:l)
				return h
			-- displayConsoleRegions is not active, so
			-- it's not put on any list, and won't display
			Nothing -> return h

-- | Closes a console region. Once closed, the region is removed from the
-- display.
closeConsoleRegion :: ConsoleRegionHandle -> IO ()
closeConsoleRegion h@(ConsoleRegionHandle tv) = do
	rl <- getRegionList
	atomically $ do
		v <- tryReadTMVar rl
		case v of
			Just l ->
				let !l' = filter (/= h) l
				in putTMVar rl l'
			_ -> return () 
		r <- readTVar tv
		let !r' = r { regionActive = False }
		writeTVar tv r'

-- | Closes the console region and displays the passed value in the
-- scrolling area above the active console regions.
finishConsoleRegion :: Outputable v => ConsoleRegionHandle -> v -> IO ()
finishConsoleRegion h@(ConsoleRegionHandle tv) v = do
	let output = toOutput v
	rl <- getRegionList
	displayimmediate <- atomically $ do
		r <- readTVar tv
		let !r' = r { regionContent = output, regionActive = False }
		writeTVar tv r'
		l <- fromMaybe [] <$> tryReadTMVar rl
		return $ not (regionActive r) || h `notElem` l
	-- If the console region was not active, or is not in the region
	-- list, the displayThread won't handle displaying the output,
	-- so do so now.
	when displayimmediate $ 
		outputConcurrent output

type RegionSnapshot = ([ConsoleRegionHandle], [Region])

data DisplayChange
	= BufferChange OutputBuffer
	| RegionChange RegionSnapshot
	| EndSignal ()

displayThread :: RegionList -> STM OutputBuffer -> TMVar () -> IO ()
displayThread r bufferwaiter endsignal = do
	(orighandles, origregions) <- atomically $ do
		hs <- readTMVar r
		rs <- readRegions hs
		return (hs, rs)
	go (orighandles, origregions)
  where
	go (orighandles, origregions) = do
		change <- atomically $
			(RegionChange <$> regionWaiter (orighandles, origregions))
				`orElse`
			(RegionChange <$> regionListWaiter r orighandles)
				`orElse`
			(BufferChange <$> bufferwaiter)
				`orElse`
			(EndSignal <$> takeTMVar endsignal)
		case change of
			RegionChange (handles, regions) -> do
				-- XXX redisplay the regions
				go (handles, regions)
			BufferChange buffer -> do
				-- XXX move to above regions and then:
				emitOutputBuffer stdout buffer
				-- XXX look for closed regions, remove from
				-- list, and also emit them here
				-- XXX then redisplay the regions
				go (orighandles, origregions)
			EndSignal () -> return ()

readRegions :: [ConsoleRegionHandle] -> STM [Region]
readRegions = mapM (\(ConsoleRegionHandle h) -> readTVar h)

-- Wait for any changes to the region list, eg adding or removing a handle.
regionListWaiter :: RegionList -> [ConsoleRegionHandle] -> STM RegionSnapshot
regionListWaiter r orighandles = do
	handles <- readTMVar r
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
