import Control.Concurrent.Async
import Control.Concurrent
import System.Console.Concurrent
import System.Console.Regions
import System.Process

main = displayConsoleRegions $ do
	mapConcurrently download [1..5]
		`concurrently` mapM_ message [1..20]
		`concurrently` ls
	mapConcurrently download [6..8]

message :: Int -> IO ()
message n = do
	threadDelay 300000
	outputConcurrent ("Message " ++ show n ++ "\n")

download :: Int -> IO ()
download n = withConsoleRegion ConsoleLine $ \r -> do
	threadDelay (10000 * n)
	setConsoleRegion r basemsg
	go n r
  where
	basemsg = "Download " ++ show n
	go c r
		| c < 1 = finishConsoleRegion r
			(basemsg ++ " done!\n  Took xxx seconds.")
		| otherwise = do
			threadDelay 1000000
			appendConsoleRegion r " ... "
			go (c-1) r

ls :: IO ()
ls = do
	threadDelay 1000000
	(Nothing, Nothing, Nothing, p) <- createProcessConcurrent (proc "ls" ["-C"])
	outputConcurrent "started running ls >>>\n"
	_ <- waitForProcess p
	outputConcurrent "<<< ls is done!\n"
	return ()
	
	
