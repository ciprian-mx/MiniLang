import Data.Monoid (Sum (..), All (..))
import Text.Read (readMaybe)

parseOp :: String -> Either String BinOp
parseOp "+" = Right Add
parseOp "-" = Right Sub
parseOp "*" = Right Mul
parseOp "/" = Right Div
parseOp op  = Left ("Unknown operator: " ++ op)

parseAtom :: String -> Expr String
parseAtom s = case readMaybe s of
  Just n  -> Val n
  Nothing -> Var s

-- Parsează "10 + 5" folosind notația `do` pe Either!
parseSimple :: String -> Either String (Expr String)
parseSimple input = case words input of
  [a, opStr, b] -> do
    op <- parseOp opStr
    return (Bin op (parseAtom a) (parseAtom b))
  _ -> Left "Format asteptat: <numar> <op> <numar> (ex: 10 + 5)"

isOperator :: String -> Bool
isOperator x
 | x == "+" = True
 | x == "-" = True
 | x == "*" = True
 | x == "/" = True
 | otherwise = False

calculate :: String -> Int -> Int -> Int
calculate "/" _ 0 = 0
calculate "/" x y = x `div` y
calculate "+" x y = x + y
calculate "-" x y = x - y
calculate "*" x y = x * y
calculate _ _ _ = -1 

applyTwice :: (Int -> Int) -> Int -> Int
applyTwice f x = f (f x) 

extractOperators :: String -> [String]
extractOperators xs = filter (isOperator) (words xs)

evalBatch :: String -> Int -> [Int] -> [Int]
evalBatch op x xs = map (\y -> calculate op y x) xs

applyAll :: [(String, Int)] -> Int -> Int
applyAll ops x = foldl step x ops
  where
    step acc (op, n) = calculate op acc n

data BinOp = Add | Sub | Mul | Div
  deriving (Eq)

data Expr a
  = Val Int
  | Var a
  | Bin BinOp (Expr a) (Expr a)
  deriving (Eq)

ex1 :: Expr String
ex1 = Bin Mul (Bin Add (Val 2) (Val 3)) (Bin Sub (Val 10) (Val 4))

ex2 :: Expr String 
ex2 = Bin Mul (Bin Add (Var "x") (Val 3)) (Val 2)

evalOp :: BinOp -> Int -> Int -> Either String Int
evalOp Add x y = Right (x + y)
evalOp Sub x y = Right (x - y)
evalOp Mul x y = Right (x * y)
evalOp Div _ 0 = Left "Division by zero"
evalOp Div x y = Right (x `div` y)

type Env = [(String, Int)]

eval :: Env -> Expr String -> Either String Int
eval _ (Val n) = Right n
eval env (Var name) = case lookup name env of
    Nothing -> Left ("Undefined variable:" ++ name)
    Just v -> Right v
eval env (Bin op e1 e2) = do
  v1 <- eval env e1
  v2 <- eval env e2
  evalOp op v1 v2

instance Show BinOp where
  show Add = "+"
  show Sub = "-"
  show Mul = "*"
  show Div = "/"

instance Show a => Show (Expr a) where
    show (Val n) = show n
    show (Var n) = show n
    show (Bin op e1 e2) = "(" ++ show e1 ++ show op ++ show e2 ++ ")"

class AstInfo a where
  nodeCount :: a -> Int   -- câte noduri are expresia
  depth     :: a -> Int   -- adâncimea arborelui

instance AstInfo (Expr a) where
  nodeCount (Val _)       = 1
  nodeCount (Var _) = 1
  nodeCount (Bin _ e1 e2) = 1 + nodeCount e1 + nodeCount e2

  depth (Val _)       = 1
  depth (Var _) = 1
  depth (Bin _ e1 e2) = 1 + max (depth e1) (depth e2)

optimize :: Expr a -> Expr a
optimize (Val n) = Val n
optimize (Var n) = Var n
optimize (Bin op e1 e2) = case (op, e1', e2') of
  (Add, e, Val 0)     -> e
  (Add, Val 0, e)     -> e
  (Mul, _, Val 0)     -> Val 0
  (Mul, Val 0, _)     -> Val 0
  (Mul, e, Val 1)     -> e
  (Mul, Val 1, e)     -> e
  (op', Val a, Val b) -> case evalOp op' a b of
                           Right r -> Val r
                           Left _  -> Bin op' (Val a) (Val b)
  _                   -> Bin op e1' e2'
  where
    e1' = optimize e1
    e2' = optimize e2

instance Functor Expr where
  fmap _ (Val n)        = Val n
  fmap f (Var x)        = Var (f x)
  fmap f (Bin op e1 e2) = Bin op (fmap f e1) (fmap f e2)

renameVars :: String -> Expr String -> Expr String
renameVars prefix expr = fmap (prefix ++) expr

instance Foldable Expr where
  foldMap _ (Val _)       = mempty
  foldMap f (Var x)       = f x
  foldMap f (Bin _ e1 e2) = foldMap f e1 <> foldMap f e2

getVars :: Expr String -> [String]
getVars expr = foldMap (\x -> [x]) expr 

isConstant :: Expr a -> Bool
isConstant expr = getAll (foldMap (\_ -> All False) expr)

main :: IO ()
main = do
  putStrLn "MiniLang > scrie o expresie (ex: 10 + 5) sau 'quit':"
  line <- getLine
  if line == "quit"
    then putStrLn "La revedere!"
    else do
      case parseSimple line >>= eval [] of
        Left err  -> putStrLn ("Eroare: " ++ err)
        Right val -> putStrLn ("Rezultat: " ++ show val)
      main