module MiniLang.AST where

import Data.Monoid (All (..))

data BinOp = Add | Sub | Mul | Div
  deriving (Eq)

data Expr a
  = Val Int
  | Var a
  | Bin BinOp (Expr a) (Expr a)
  deriving (Eq)

instance Show BinOp where
  show Add = "+"
  show Sub = "-"
  show Mul = "*"
  show Div = "/"

instance Show a => Show (Expr a) where
  show (Val n)        = show n
  show (Var x)        = show x
  show (Bin op e1 e2) = "(" ++ show e1 ++ " " ++ show op ++ " " ++ show e2 ++ ")"

class AstInfo a where
  nodeCount :: a -> Int
  depth     :: a -> Int

instance AstInfo (Expr a) where
  nodeCount (Val _)       = 1
  nodeCount (Var _)       = 1
  nodeCount (Bin _ e1 e2) = 1 + nodeCount e1 + nodeCount e2

  depth (Val _)       = 1
  depth (Var _)       = 1
  depth (Bin _ e1 e2) = 1 + max (depth e1) (depth e2)

instance Functor Expr where
  fmap _ (Val n)        = Val n
  fmap f (Var x)        = Var (f x)
  fmap f (Bin op e1 e2) = Bin op (fmap f e1) (fmap f e2)

instance Foldable Expr where
  foldMap _ (Val _)       = mempty
  foldMap f (Var x)       = f x
  foldMap f (Bin _ e1 e2) = foldMap f e1 <> foldMap f e2

renameVars :: String -> Expr String -> Expr String
renameVars prefix expr = fmap (prefix ++) expr

getVars :: Expr String -> [String]
getVars expr = foldMap (\x -> [x]) expr

isConstant :: Expr a -> Bool
isConstant expr = getAll (foldMap (\_ -> All False) expr)
