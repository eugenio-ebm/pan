{-# LANGUAGE BangPatterns #-}

module Pan.Eval
  ( eval
  ) where

import Control.Monad.Fix
  ( mfix
  )
import Control.Monad.Reader

import Pan.Expr
  ( Op (..)
  , Expr (..)
  )

import Pan.Val
  ( Val
  )
import qualified Pan.Val as V

eval :: Expr -> Val
eval expr = runReader (eval' expr) []
  where
    eval' :: Expr -> Reader [(String, Val)] Val
    eval' (Let lhs rhs body) = do
      !rhs' <- mfix $ \rhs' -> local ((lhs, rhs') :) (eval' rhs)
      local ((lhs, rhs') :) (eval' body)
    eval' (Lam param body) = do
      env <- ask
      return (V.Clo param body env)
    eval' (BinOp op lhs rhs) = do
      lhs' <- eval' lhs
      rhs' <- eval' rhs
      case (op, lhs', rhs') of
        (Add, V.Int l, V.Int r) -> return $ V.Int (l + r)
        (Sub, V.Int l, V.Int r) -> return $ V.Int (l - r)
        (Mul, V.Int l, V.Int r) -> return $ V.Int (l * r)
    eval' (UnOp op e) = do
      e' <- eval' e
      case (op, e') of
        (Add, V.Int v) -> return (V.Int v)
        (Sub, V.Int v) -> return (V.Int (- v))
    eval' (App f arg) = do
      !arg' <- eval' arg
      f' <- eval' f
      case f' of
        (V.Clo param body env) -> do
          local (const $ (param, arg') : env) (eval' body)
    eval' (Var x) = do
      v <- asks (lookup x)
      case v of
        Just v' -> return v'
        Nothing -> error $ "Unbounded variable '" ++ x ++ "'"
    eval' (Int v) = return (V.Int v)
