module Main where

import Data.Char (isUpper, isLower, isDigit, isPunctuation, isSymbol)

data Strength = Weak | Fair | Good | Strong | VeryStrong
  deriving (Show, Eq, Ord)

type Check = String -> Int

-- Individual checks, each returning a score (0 or 1)

hasMinLength :: Int -> Check
hasMinLength n pw = if length pw >= n then 1 else 0

hasUpperCase :: Check
hasUpperCase pw = if any isUpper pw then 1 else 0

hasLowerCase :: Check
hasLowerCase pw = if any isLower pw then 1 else 0

hasDigit :: Check
hasDigit pw = if any isDigit pw then 1 else 0

hasSpecialChar :: Check
hasSpecialChar pw = if any (\c -> isPunctuation c || isSymbol c) pw then 1 else 0

hasGoodLength :: Check
hasGoodLength pw = if length pw >= 12 then 1 else 0

-- Combine all checks into a total score (0–6)
totalScore :: String -> Int
totalScore pw = sum $ map ($ pw) checks
  where
    checks =
      [ hasMinLength 8
      , hasUpperCase
      , hasLowerCase
      , hasDigit
      , hasSpecialChar
      , hasGoodLength
      ]

-- Map score to strength level
scoreToStrength :: Int -> Strength
scoreToStrength s
  | s <= 1    = Weak
  | s == 2    = Fair
  | s == 3    = Good
  | s == 4    = Strong
  | otherwise = VeryStrong

-- Produce user-friendly feedback
feedback :: String -> [String]
feedback pw = concatMap (\(check, msg) -> [msg | check pw == 0]) rules
  where
    rules =
      [ (hasMinLength 8,  "- Use at least 8 characters")
      , (hasUpperCase,    "- Add an uppercase letter")
      , (hasLowerCase,    "- Add a lowercase letter")
      , (hasDigit,        "- Add a digit")
      , (hasSpecialChar,  "- Add a special character (!@#$...)")
      , (hasGoodLength,   "- Consider using 12+ characters for extra strength")
      ]

-- Format the strength rating with a visual bar
strengthBar :: Strength -> String
strengthBar s = "[" ++ filled ++ empty ++ "] " ++ show s
  where
    level = case s of
      Weak       -> 1
      Fair       -> 2
      Good       -> 3
      Strong     -> 4
      VeryStrong -> 5
    filled = replicate level '#'
    empty  = replicate (5 - level) '-'

-- Analyse a password and return a full report
analyse :: String -> String
analyse pw = unlines $
    [ "Password:  " ++ mask pw
    , "Score:     " ++ show score ++ "/6"
    , "Strength:  " ++ strengthBar strength
    ] ++ if null tips then ["No suggestions — great password!"]
         else "Suggestions:" : tips
  where
    score    = totalScore pw
    strength = scoreToStrength score
    tips     = feedback pw
    mask s   = take 2 s ++ replicate (length s - 2) '*'

main :: IO ()
main = do
  putStrLn "=== Password Strength Checker ==="
  loop
  where
    loop = do
      putStr "\nEnter a password (or 'quit' to exit): "
      pw <- getLine
      if pw == "quit"
        then putStrLn "Goodbye!"
        else do
          putStrLn ""
          putStr (analyse pw)
          loop
