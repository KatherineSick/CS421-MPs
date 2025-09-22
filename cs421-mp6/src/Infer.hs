{-# LANGUAGE LambdaCase #-}
module Infer where

import Common

import Control.Monad.Writer (listen)
import Control.Monad.Except (throwError)
import Data.Map.Strict as H (Map, insert, lookup, empty, fromList, singleton)
import GHC.Int (eqInt32)

  {- question 1: fresh instance function -}

freshInst :: PolyTy -> Infer MonoTy
freshInst (Forall _ (TyVar tau)) = return (TyVar tau)
freshInst (Forall qVars tau) = do
  temp <- mapM (const fresh) qVars
  let temp1 = H.fromList (zip qVars (map TyVar temp))
  return (apply temp1 tau)
  

  {- question 2: occurs check -}

occurs :: VarId -> MonoTy -> Bool
occurs i (TyVar tau) = i == tau
occurs i (TyConst _ tau) = any (occurs i) tau

  {- question 3: unification -}

unify :: [Constraint] -> Infer Substitution
unify [] = return empty
unify ((x :~: y) : xs) | x == y = unify xs
  | TyConst temp arg <- x, TyConst temp1 arg1 <- y =
      if temp == temp1 then unify (zipWith (:~:) arg arg1 ++ xs)
      else throwError (Can'tMatch x y)
  | TyConst _ _ <- x, TyVar _ <- y =
      unify ((y :~: x) : xs)
  | TyVar temp <- x =
      if occurs temp y
        then throwError (InfiniteType temp y)
        else do
          let temp2 = substInit temp y
          algo <- unify (map (apply temp2) xs)
          return (substCompose (substInit temp (apply algo y)) algo)

  {- question 4: type inference -}

infer :: TypeEnv -> Exp -> Infer MonoTy
infer env exp = case exp of 
  ConstExp x ->
    freshInst (constTySig x)
  VarExp x ->
    case H.lookup x env of
      Just temp -> freshInst temp
      Nothing -> throwError (LookupError x)
  MonOpExp m e -> do
    temp <- freshTau
    (x, y) <- listen (infer env e)
    temp1 <- unify y
    temp2 <- freshInst (monopTySig m)
    constrain (funTy x temp) temp2
    return (apply temp1 temp)
  BinOpExp b e1 e2 -> do
    temp <- freshTau
    (x, y) <- listen (infer env e1)
    temp1 <- unify y
    (x1, y1) <- listen (infer env e2)
    temp2 <- unify y1
    temp3 <- freshInst (binopTySig b)
    constrain (funTy x (funTy x1 temp)) temp3
    return (apply (substCompose temp2 temp1) temp)
  IfExp e1 e2 e3 -> do
    (x, y) <- listen (infer env e1)
    temp <- unify y
    constrain x boolTy
    (x1, y1) <- listen (infer env e2)
    temp1 <- unify y1
    (x2, y2) <- listen (infer env e3)
    temp2 <- unify y2
    constrain x1 x2
    return (apply (substCompose temp2 (substCompose temp1 temp)) x1)
  AppExp e1 e2 -> do
    temp <- freshTau
    (x, y) <- listen (infer env e1)
    temp1 <- unify y
    (x1, y1) <- listen (infer env e2)
    temp2 <- unify y1
    constrain x (funTy x1 temp)
    return (apply (substCompose temp2 temp1) temp)
  FunExp x e -> do
    temp <- freshTau
    temp1 <- freshTau
    let env1 = H.insert x (quantifyMonoTy temp) env
    (x, y) <- listen (infer env1 e)
    temp2 <- unify y
    constrain temp1 (funTy temp x)
    return (apply temp2 temp1)
  LetExp x e1 e2 -> do
    (tau, y) <- listen (infer env e1)
    temp <- unify y
    let env1 = apply temp env
    let tau1 = apply temp tau
    let tau2 = gen env1 tau1
    infer (H.insert x tau2 env1) e2
  LetRecExp f x e1 e2 -> do
    temp <- freshTau
    temp1 <- freshTau
    let var1 = funTy temp temp1
    let var2 = polyTyOfMonoTy var1
    let var3 = H.insert f var2 env
    let var4 = polyTyOfMonoTy temp
    let var5 = H.insert x var4 var3
    (x, y) <- listen (infer var5 e1)
    temp2 <- unify ((temp1 :~: x) : y)
    let env1 = apply temp2 env
    let var6 = apply temp2 var1
    let var7 = gen env1 var6
    let env2 = H.insert f var7 env
    (x1, y1) <- listen (infer env2 e2)
    temp3 <- unify y1
    return (apply (substCompose temp3 temp2) x1)

inferInit :: TypeEnv -> Exp -> Infer PolyTy
inferInit env e = do
  (tau, constraints) <- listen $ infer env e
  substitution <- unify constraints
  return $ quantifyMonoTy $ apply substitution tau

inferDec :: TypeEnv -> Dec -> Infer (TypeEnv, PolyTy)
inferDec env (AnonDec e') = do
  tau <- inferInit env e'
  return (env, tau)
inferDec env (LetDec x e') = do
  tau <- inferInit env (LetExp x e' (VarExp x))
  return (H.insert x tau env, tau)
inferDec env (LetRec f x e') = do
  tau <- inferInit env (LetRecExp f x e' (VarExp f))
  return (H.insert f tau env, tau)