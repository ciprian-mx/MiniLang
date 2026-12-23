module Main where

import MiniLang.AST
import Text.Read (readMaybe)

type Env = [(String, Int)]

evalOp :: BinOp -> Int -> Int -> Either String Int
evalOp Add x y = Right (x + y)
evalOp Sub x y = Right (x - y)
evalOp Mul x y = Right (x * y)
evalOp Div _ 0 = Left "Division by zero"
evalOp Div x y = Right (x `div` y)

eval :: Env -> Expr String -> Either String Int
eval _ (Val n) = Right n
eval env (Var name) = case lookup name env of
  Nothing -> Left ("Undefined variable: " ++ name)
  Just v  -> Right v
eval env (Bin op e1 e2) = do
  v1 <- eval env e1
  v2 <- eval env e2
  evalOp op v1 v2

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

parseSimple :: String -> Either String (Expr String)
parseSimple input = case words input of
  [a, opStr, b] -> do
    op <- parseOp opStr
    return (Bin op (parseAtom a) (parseAtom b))
  _ -> Left "Format asteptat: <numar> <op> <numar> (ex: 10 + 5)"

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
