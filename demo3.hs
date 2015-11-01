import Control.Concurrent.Async
import System.Console.Concurrent
import System.Process

main = withConcurrentOutput $
	createProcessConcurrent (proc "ls" [])
		`concurrently`
	createProcessConcurrent (proc "who" [])
