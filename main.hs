import Data.List
import Data.Maybe (fromMaybe)
import Data.Char

import System.IO.Error
import System.IO.Unsafe

type Stack = ([Int], [Int])
type InstructionSet = ([Instruction], [Instruction])

main :: IO ()
main = do
    -- evalBF "++++++++[>++++[>++>+++>+++>+<<<<-]>+>+>->>+[<]<-]>>.>---.+++++++..+++.>>.<-.<.+++.------.--------.>>+.>++."
    evalBF "++++>++++>++++<<[[-]>]"

evalBF :: String -> IO ()
evalBF s = do
    print $ execute (createStack 100) (parse s)
    return ()

moveLeft :: ([a], [a]) -> ([a], [a])
moveLeft ([], r) = ([], r)
moveLeft (l, r) = (init l, [last l] ++ r)

moveRight :: ([a], [a]) -> ([a], [a])
moveRight (l, r) = (l ++ [head r], tail r)

add :: Stack -> Stack
add (l, r) = (l , mod (head r + 1) 255  : tail r)

substract :: Stack -> Stack
substract (l, r) = (l , mod (head r - 1) 255  : tail r)

execute :: Stack -> InstructionSet -> Stack
execute st (_, []) = st
execute st is
    | (current is) == MoveLeft = execute (moveLeft st) (moveRight is)
    | (current is) == MoveRight = execute (moveRight st) (moveRight is)
    | (current is) == Add = execute (add st) (moveRight is)
    | (current is) == Substract = execute (substract st) (moveRight is)
    | (current is) == OpenLoop = loop st (moveRight is)
    | (current is) == CloseLoop = execute st (moveRight is)
    -- | (current is) == Print = do
    --     putChar $ chr $ current st
    --     res <- execute st (moveRight is)
    --     return res

current :: ([a], [a]) -> a
current = head . snd

currentIO :: IO ([Int], [Int]) -> Int
currentIO i = unsafePerformIO $ do
    result <- tryIOError i
    return $ case result of
        Left _  -> 0
        Right a -> current a

loop :: Stack -> InstructionSet -> Stack
loop st is = execute (op st) remainder
    where
        op = until ((==0) . current) (\x -> execute x loopIS)
        loopIS = ([], (flip take <*> getClosurePoint) (snd is))
        remainder = ([], (flip drop <*> getClosurePoint) (snd is))

warpToLoopStart :: InstructionSet -> InstructionSet
warpToLoopStart (l, r) = (dropWhileR (/=OpenLoop) l, takeWhileR (/=OpenLoop) l ++ r)
    where
        takeWhileR f = reverse . takeWhile f . reverse
        dropWhileR f = reverse . dropWhile f . reverse

createStack :: Int -> Stack
createStack n = ([], take n $ repeat 0)

data Instruction = MoveRight
    | MoveLeft
    | Add
    | Substract
    | Print
    | Read
    | OpenLoop
    | CloseLoop
    | Error
    deriving (Eq, Show)

parse :: String -> InstructionSet
parse s = ([],  map (\x -> case x of
    '>' -> MoveRight
    '<' -> MoveLeft
    '+' -> Add
    '-' -> Substract
    '.' -> Print
    ',' -> Read
    '[' -> OpenLoop
    ']' -> CloseLoop
    _   -> Error) s)

getClosurePoint :: [Instruction] -> Int
getClosurePoint  = length . getClosurePoint' 0

getClosurePoint' :: Int -> [Instruction] -> [Instruction]
getClosurePoint' _ [] = []
getClosurePoint' c (i:is)
    | i == CloseLoop = if c == 0 then i:[] else i:(getClosurePoint' (c-1) is)
    | i == OpenLoop = i:(getClosurePoint' (c+1) is)
    | otherwise = i:(getClosurePoint' c is)

