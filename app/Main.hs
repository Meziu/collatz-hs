import Control.DeepSeq (deepseq)

-- Collatz sequence length calculator.
-- Given a whole number, returns the number of steps needed
-- to get to 1 according to the collatz sequence.
collatz :: Int -> Int
collatz x
  | x == 1 = 0
  | even x = 1 + collatz (div x 2)
  | otherwise = 1 + collatz (3 * x + 1)

main :: IO ()
main = do
  map collatz [1 :: Int .. 30000000] `deepseq` return ()
  putStrLn "Finished"
