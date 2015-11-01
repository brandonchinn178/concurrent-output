import Control.Concurrent.Async
import System.Console.Concurrent
import System.Process

main = withConcurrentOutput $ do
	(_,_,_,h) <- createProcessConcurrent (proc "ls" [])
	waitForProcessConcurrent h
	createProcessConcurrent (proc "vim" [])
