module Eval3
  ( eval
  , Env
  )
where

import           AST
import           Monads
import qualified Data.Map.Strict               as M
import           Data.Maybe
import           Data.Strict.Tuple
import           Control.Monad                  ( liftM
                                                , ap
                                                )

-- Entornos
type Env = M.Map Variable Int

-- Entorno nulo
initEnv :: Env
initEnv = M.empty

-- Ejercicio 3.a: Proponer una nueva m\'onada que  
-- lleve una traza de ejecución (además de manejar errores y estado).
-- y dar su instancia de mónada. Llamarla |StateErrorTrace|. 
newtype StateErrorTrace a = 
  StateErrorTrace {runStateErrorTrace :: Env -> Either Error (Pair a (Pair Env Trace))}

-- Recuerde agregar las siguientes instancias para calmar al GHC:
instance Functor StateErrorTrace where
  fmap = liftM

instance Applicative StateErrorTrace where
  pure  = return
  (<*>) = ap

instance Monad StateErrorTrace where
  return x = StateErrorTrace (\s -> Right (x :!: (s :!: "")))
  m >>= f = StateErrorTrace (\s ->
    case runStateErrorTrace m s of
      Left err -> Left err
      Right (x :!: (s' :!: t1)) ->
        case runStateErrorTrace (f x) s' of
          Left err -> Left err
          Right (y :!: (s'' :!: t2)) -> Right (y :!: (s'' :!: (t1 ++ t2))))

-- Ejercicio 3.b: Resolver en Monad.hs

-- Ejercicio 3.c: Dar una instancia de MonadTrace para StateErrorTrace.
instance MonadTrace StateErrorTrace where
  trace t = StateErrorTrace (\s -> Right (() :!: (s :!: t)))

-- Ejercicio 3.d: Dar una instancia de MonadError para StateErrorTrace.
instance MonadError StateErrorTrace where
  throw e = StateErrorTrace (\_ -> Left e)

-- Ejercicio 3.e: Dar una instancia de MonadState para StateErrorTrace.
instance MonadState StateErrorTrace where
  lookfor v = StateErrorTrace (\s ->
    case M.lookup v s of
      Nothing -> Left UndefVar
      Just n -> Right (n :!: (s :!: "")))
  update v i = StateErrorTrace (\s -> Right (() :!: (M.insert v i s :!: "")))

-- Ejercicio 3.f: Implementar el evaluador utilizando la monada StateErrorTrace.
-- Evalua un programa en el estado nulo

eval :: Comm -> Either Error (Env, Trace)
eval p = case runStateErrorTrace (stepCommStar p) initEnv of
  Left err -> Left err
  Right (_ :!: (s :!: t)) -> Right (s, t)

-- Evalua multiples pasos de un comando, hasta alcanzar un Skip
stepCommStar :: (MonadState m, MonadError m, MonadTrace m) => Comm -> m ()
stepCommStar Skip = return ()
stepCommStar c    = stepComm c >>= \c' -> stepCommStar c'

-- Evalua un paso de un comando
stepComm :: (MonadState m, MonadError m, MonadTrace m) => Comm -> m Comm
stepComm Skip = return Skip
stepComm (Let var exp) = do
  n <- evalExp exp
  update var n
  trace ("Let " ++ var ++ " = " ++ show n ++ "\n")
  return Skip
stepComm (Seq Skip c2) = return c2
stepComm (Seq c1 c2) = do
  c1' <- stepComm c1
  return (Seq c1' c2)
stepComm (IfThenElse exp c1 c2) = do
  cond <- evalExp exp
  if cond then return c1 else return c2
stepComm (Repeat exp com) =
  return (Seq com (IfThenElse exp Skip (Repeat exp com)))

-- Evalua una expresion 
evalExp :: (MonadState m, MonadError m, MonadTrace m) => Exp a -> m a
evalExp (Const n) = return n
evalExp (Var var) = lookfor var
evalExp (UMinus exp) = do
  n <- evalExp exp
  return (-n)
evalExp (Plus e1 e2) = do
  n1 <- evalExp e1
  n2 <- evalExp e2
  return (n1 + n2)
evalExp (Minus e1 e2) = do
  n1 <- evalExp e1
  n2 <- evalExp e2
  return (n1 - n2)
evalExp (Times e1 e2) = do
  n1 <- evalExp e1
  n2 <- evalExp e2
  return (n1 * n2)
evalExp (Div e1 e2) = do
  n1 <- evalExp e1
  n2 <- evalExp e2
  if n2 == 0
    then throw DivByZero
    else return (n1 `div` n2)

evalExp (VarInc x) = do
  n <- lookfor x
  update x (n + 1)
  trace (x ++ "++ (" ++ x ++ " = " ++ show (n + 1) ++ ")\n")
  return (n + 1)
evalExp (VarDec x) = do
  n <- lookfor x
  update x (n - 1)
  trace (x ++ "-- (" ++ x ++ " = " ++ show (n - 1) ++ ")\n")
  return (n - 1)

evalExp BTrue = return True
evalExp BFalse = return False
evalExp (Lt e1 e2) = do
  n1 <- evalExp e1
  n2 <- evalExp e2
  return (n1 < n2)
evalExp (Gt e1 e2) = do
  n1 <- evalExp e1
  n2 <- evalExp e2
  return (n1 > n2)
evalExp (And e1 e2) = do
  b1 <- evalExp e1
  b2 <- evalExp e2
  return (b1 && b2)
evalExp (Or e1 e2) = do
  b1 <- evalExp e1
  b2 <- evalExp e2
  return (b1 || b2)
evalExp (Not exp) = do
  b <- evalExp exp
  return (not b)
evalExp (Eq e1 e2) = do
  n1 <- evalExp e1
  n2 <- evalExp e2
  return (n1 == n2)
evalExp (NEq e1 e2) = do
  n1 <- evalExp e1
  n2 <- evalExp e2
  return (n1 /= n2)