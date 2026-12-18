-----------------------------------------------------------------------------
-- Copyright 2020-2021, Microsoft Research, Daan Leijen, Alex Reinking, Anton Lorenzen
--
-- This is free software; you can redistribute it and/or modify it under the
-- terms of the Apache License, Version 2.0. A copy of the License can be
-- found in the LICENSE file at the root of this distribution.
-----------------------------------------------------------------------------
{-# LANGUAGE NamedFieldPuns, GeneralizedNewtypeDeriving  #-}

{----------------------------------------------------------------------------
-- precise automatic reference counting (now called "Perceus")
-- See: https://www.microsoft.com/en-us/research/uploads/prod/2020/11/perceus-tr-v4.pdf

Notes:
- The monad has a borrowed and owned (multi-set) environment just like the paper
- The live variable set is a state
- To calculate the live variables we visit the expression tree _in reverse_
  (see the parcDefGroup, and parcExpr for let-bindings and applications for example)
- That still works with the borrowed and owned environments as those stay
  the same in a scope.
----------------------------------------------------------------------------}

module Backend.C.Parc ( parcCore, BoxForm(..), getBoxForm' ) where

import Lib.Trace (trace)
import Control.Monad
import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.Maybe ( catMaybes, fromMaybe, isJust, mapMaybe )
import Data.Char
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Set ( (\\) )
import qualified Data.Set as S

import Kind.Newtypes
import Type.Type
import qualified Type.Pretty as Pretty

import Lib.PPrint
import Common.NamePrim
import Common.Failure
import Common.Unique
import Common.Syntax hiding (scanFields)

import Core.Core
import Core.CoreVar
import Core.Pretty
import Core.Borrowed ( Borrowed, borrowedLookup )

--------------------------------------------------------------------------
-- Reference count transformation
--------------------------------------------------------------------------

parcCore :: Pretty.Env -> Platform -> Newtypes -> Borrowed -> Bool -> Core -> Unique Core
parcCore penv platform newtypes borrowed enableSpecialize core
  = do defs <- runParc penv platform newtypes borrowed enableSpecialize (parcDefGroups True (coreProgDefs core))
       return core{coreProgDefs=defs}
  where penv' = penv{Pretty.coreShowDef=True,Pretty.coreShowTypes=False,Pretty.fullNames=False}
        tr d = trace (show (vcat (map (prettyDefGroup penv') d)))

--------------------------------------------------------------------------
-- Definition groups
--------------------------------------------------------------------------

parcDefGroups :: Bool -> DefGroups -> Parc DefGroups
parcDefGroups topLevel = reverseMapM (parcDefGroup topLevel)

parcDefGroup :: Bool -> DefGroup -> Parc DefGroup
parcDefGroup topLevel dg
  = case dg of
      DefRec    defs -> DefRec    <$> reverseMapM (parcDef topLevel) defs
      DefNonRec def  -> DefNonRec <$> parcDef topLevel def

-- todo: should inline definitions use borrowing as well?
parcDef :: Bool -> Def -> Parc Def
parcDef topLevel def
  = (if topLevel then isolated_ else id) $
    withCurrentDef def $
    do -- parcTrace "enter def"
       expr <- (if topLevel then parcTopLevelExpr (defSort def) else parcExpr) (defExpr def)
       return def{defExpr=expr}


--------------------------------------------------------------------------
-- Main PARC algorithm
--------------------------------------------------------------------------

parcTopLevelExpr :: DefSort -> Expr -> Parc Expr
parcTopLevelExpr ds@(DefFun bs _) expr
  = case expr of
      TypeLam tpars body
        -> TypeLam tpars <$> parcTopLevelExpr ds body
      Lam pars eff body
        -> do let parsBs = zip pars $ bs ++ repeat Own
              let parsSet = S.fromList $ map fst $ filter (\x -> snd x == Own) parsBs
              (dups, body') <- parcLam expr parsSet body
              return (maybeStats dups $ Lam pars eff body')
      _ -> parcExpr expr
parcTopLevelExpr _ expr = parcExpr expr

parcExpr :: Expr -> Parc Expr
parcExpr expr
  = case expr of
      App (Var name _) _ | getName name == nameLazyMemoizeTarget
        -> do return expr
      --App (Var name varInfo) [var, conApp] | getName name == nameLazyMemoize
      --  -> do conApp' <- parcExpr conApp
      --        return $ App (Var name varInfo) [var, conApp']

      TypeLam tpars body
        -> TypeLam tpars <$> parcExpr body
      TypeApp body targs
        -> (`TypeApp` targs) <$> parcExpr body
      Lam pars eff body
        -> do let parsSet = S.fromList pars
              (dups, body') <- parcLam expr parsSet body
              return (maybeStats dups $ Lam pars eff body')
      Var tname info | infoIsRefCounted info
        -> do -- parcTrace ("refcounted: " ++ show tname ++ ": " ++ show info)
              fromMaybe expr <$> useTName tname

      -- Functions/Externals are not reference-counted,
      -- but they need to be wrapped if they appear outside of an application.
      -- todo: reduce type app application?
      Var tname info -- InfoArity/External/Field are not reference-counted
        -> do -- parcTrace ("not refcounted: " ++ show tname ++ ": " ++ show info)
              bs <- getParamInfos (getName tname)
              if Borrow `notElem` bs
                then return expr
                else do
                  -- parcTrace $ "Wrapping: " ++ show tname
                  case splitFunScheme $ typeOf expr of
                    Just (ts, as, eff, _)
                      -> do parcExpr $ addTypeLambdas ts $ addLambdas as eff
                              $ addApps (map (flip Var InfoNone . uncurry TName) as) $ addTypeApps ts
                              $ Var tname info
                    Nothing
                      -> return expr

      -- If the function is refcounted, it may need to be dupped.
      -- On the other hand, we want to avoid an infinite recursion with
      -- the wrapping if it is not ref-counted.
      App inner@(Var tname info) args
        -> parcBorrowApp tname info inner args
      App inner@(TypeApp (Var tname info) targs) args
        -> parcBorrowApp tname info inner args
      App fn args
        -> do args' <- reverseMapM parcExpr args
              fn'   <- parcExpr fn
              return $ App fn' args'
      Lit _
        -> return expr
      Con ctor repr
        -> return expr
      Let [] body
        -> parcExpr body
      Let (DefNonRec def:dgs) body | Just (owner,_) <- borrowedRead (defExpr def)
        -> do ownerBorrowed <- isBorrowed owner
              if not ownerBorrowed
                then parcLet def dgs body
                else do -- the name is borrowed in its scope: no drop at its end, and a dup at each owned use
                        body1 <- scoped (S.singleton (defTName def)) $ parcExpr (Let dgs body)
                        -- the read itself goes through with the primitive's own parameter info (`^t`), which borrows the owner
                        -- (which can wrap the read to drop an index after it)
                        expr1 <- parcExpr (defExpr def)
                        read  <- case swapBorrowedRead expr1 of
                                   (read,1) -> return read
                                   _        -> failure ("Backend.C.Parc.parcExpr: expecting one inline array read in: " ++ show expr1)
                        return $ makeLet [DefNonRec def{defExpr = read}] body1
      Let (DefNonRec def:dgs) body
        -> parcLet def dgs body
      Let (DefRec _ : _) _
        -> failure "Backend.C.Parc.parcExpr: Recursive definition in let"
      Case vars brs | caseIsNormalized vars brs
        -> Case vars <$> parcBranches (varNames vars) brs
      Case _ _
        -> do nexpr <- normalizeCase expr
              parcExpr nexpr

parcLet :: Def -> [DefGroup] -> Expr -> Parc Expr
parcLet def dgs body
  = do def1  <- -- check if we need to name a result in case it will be dropped
                do mbDrop <- if (nameIsNil (defName def)) then genDrop (defTName def) else return Nothing
                   case mbDrop of
                     Just _ -- | nameIsNil (defName def)
                       -> do name <- uniqueName "res" -- name the result
                             return def{defName = name}
                     _ -> return def
       body1 <- ownedInScope (S.singleton $ defTName def1) $ parcExpr (Let dgs body)
       def2  <- parcDef False def1
       return $ makeLet [DefNonRec def2] body1

-- | The expression with each inline array read replaced by its borrowed read, and the number of reads replaced.
swapBorrowedRead :: Expr -> (Expr,Int)
swapBorrowedRead expr
  = case expr of
      App f args | Just (_,read) <- borrowedRead expr, isRead f -> (read,1)
      -- the unbox of a borrowed read must not consume its box
      App f [arg] | Just f' <- unboxBorrowed f, (arg',1) <- swapBorrowedRead arg
                 -> (App f' [arg'], 1)
      App f args -> let (f',n)   = swapBorrowedRead f
                        (args',ns) = unzip (map swapBorrowedRead args)
                    in (App f' args', n + sum ns)
      TypeApp e targs -> let (e',n) = swapBorrowedRead e in (TypeApp e' targs, n)
      Let dgs body -> let (dgs',ns) = unzip (map swapDefGroup dgs)
                          (body',n) = swapBorrowedRead body
                      in (Let dgs' body', n + sum ns)
      _ -> (expr,0)
  where
    isRead f = case f of
                 TypeApp (Var tname _) _ -> getName tname `elem` [nameIFieldAtUnsafe,nameIFieldAtUnsafe32]
                 Var tname _             -> getName tname `elem` [nameIFieldAtUnsafe,nameIFieldAtUnsafe32]
                 _ -> False
    swapDefGroup (DefNonRec d) = let (e,n) = swapBorrowedRead (defExpr d) in (DefNonRec d{defExpr = e}, n)
    swapDefGroup dg            = (dg,0)
    unboxBorrowed f = case f of
                        TypeApp (Var tname info) targs | getName tname == nameUnbox -> Just (TypeApp (Var (TName nameUnboxBorrowed (typeOf tname)) info) targs)
                        Var tname info | getName tname == nameUnbox                 -> Just (Var (TName nameUnboxBorrowed (typeOf tname)) info)
                        _ -> Nothing

-- | A read of an inline array slot, `@ifield-at-unsafe(32)(owner, ..)`, possibly unboxed: its owner, and the read without a reference of its own.
-- Bound to a name while the owner is borrowed, the read is borrowed from the owner as a pattern-bound field of a borrowed value is:
-- the owner outlives the name, since nothing drops a borrowed value in its scope, and an update consumes a dup of it, so the slot keeps its value.
-- An unboxed read unboxes borrowed (`swapBorrowedRead`).
borrowedRead :: Expr -> Maybe (TName,Expr)
borrowedRead expr
  = case expr of
      App unbox [arg] | isExternNamed nameUnbox unbox
        -> borrowedRead arg
      App (TypeApp (Var tname _) targs) args@(arg0 : _)
        -> do v <- borrowVar tname
              owner <- ownerOf arg0
              return (owner, App (TypeApp v targs) args)
      App (Var tname _) args@(arg0 : _)
        -> do v <- borrowVar tname
              owner <- ownerOf arg0
              return (owner, App v args)
      _ -> Nothing
  where
    -- the owner is passed boxed, which for a reference type (the only kind that holds an inline array) is the value itself
    ownerOf arg
      = case arg of
          Var owner _ -> Just owner
          App box [Var owner _] | isExternNamed nameBox box -> Just owner
          _ -> Nothing
    isExternNamed name e
      = case e of
          TypeApp (Var tname _) _ -> getName tname == name
          Var tname _             -> getName tname == name
          _                       -> False
    borrowVar tname
      | getName tname == nameIFieldAtUnsafe
      = Just (Var (TName nameIFieldAtBorrow (typeOf tname)) (InfoExternal "kk_ifield_fields(#1,kk_context())[kk_ifield_base(#2) + 1 + (kk_ssize_t)kk_smallint_from_integer(#4)]"))
      | getName tname == nameIFieldAtUnsafe32
      = Just (Var (TName nameIFieldAtBorrow32 (typeOf tname)) (InfoExternal "kk_ifield_fields(#1,kk_context())[kk_ifield_base(#2) + 1 + #4]"))
      | otherwise = Nothing

-- todo: this is a whole second pass. is there any way around this?
-- maybe we should track a borrowed set and presume owned, instead
-- of the other way around?
parcLam :: Expr -> S.Set TName -> Expr -> Parc ([Maybe Expr], Expr)
parcLam expr parsSet body
  = do let caps = freeLocals expr
       (body', _) <- isolateWith S.empty
                       $ withOwned S.empty
                       -- The shapes of the enclosing matches name children that the lambda does not capture:
                       -- a drop of a captured value specialized to them would add free variables after `caps`
                       -- were taken, which closure conversion then captures without a dup (a double free).
                       $ withShapes M.empty
                       $ ownedInScope (S.union caps parsSet)
                       $ parcExpr body
       dups <- foldMapM useTName caps
       pure (dups, body')

parcBorrowApp :: TName -> VarInfo -> Expr -> [Expr] -> Parc Expr
parcBorrowApp tname info inner args
  = do bs <- getParamInfos (getName tname)
       let argsBs = zip args (bs ++ repeat Own)
       (dgs, args') <- if Borrow `elem` bs
                         then unzip <$> reverseMapM (uncurry floatBorrowArg) argsBs
                         else return ([], args)
       if not (null (concat dgs))
         then -- The floated arguments are evaluated before the call, so Parc processes them as ordinary `let`s, after the call itself.
              parcExpr $ makeLet (concat dgs) (App inner args')
         else do inner' <- if infoIsRefCounted info then parcExpr inner else return inner
                 (drops, args'') <- unzip <$> reverseMapM (uncurry parcCallArg) (zip args' (map snd argsBs))
                 case catMaybes drops of
                   [] -> return $ App inner' args''
                   _  -> do appName <- uniqueName "brw"
                            let def = makeDef appName $ App inner' args''
                            return $ makeLet [DefNonRec def] $ maybeStats drops $ Var (defTName def) InfoNone

-- | When a function borrows a parameter, let-float its arguments so that a borrowed one can be dropped after the call.
-- Owned arguments are let-floated too, so the order of evaluation is unchanged.
-- Variables, owned total expressions, and expressions without a reference count stay in the call.
floatBorrowArg :: Expr -> ParamInfo -> Parc ([DefGroup], Expr)
floatBorrowArg expr parInfo
  = do platform <- getPlatform
       newtypes <- getNewtypes
       floatBorrowArgX (identityBoxedVar platform newtypes expr) expr parInfo

floatBorrowArgX :: Maybe (TName,VarInfo) -> Expr -> ParamInfo -> Parc ([DefGroup], Expr)
floatBorrowArgX boxedVar expr parInfo
  = case (expr, parInfo) of
      (Var _ _, _)
        -> return ([], expr)
      (_, Borrow) | Just _ <- boxedVar
        -> return ([], expr)
      (_, Own) | isTotal expr
        -> return ([], expr)
      (_, Borrow)
        -> do notRefCounted <- exprIsNotRefcounted expr   -- for example, small integer literals
              if notRefCounted then return ([], expr) else float "brw"
      _ -> float "own"
  where
    float prefix
      = do name <- uniqueName prefix
           let def = makeDef name expr
           return ([DefNonRec def], Var (defTName def) InfoNone)

-- | An argument left in the call; a borrowed variable that is not used after the call is dropped after it.
parcCallArg :: Expr -> ParamInfo -> Parc (Maybe Expr, Expr)
parcCallArg expr parInfo
  = do platform <- getPlatform
       newtypes <- getNewtypes
       parcCallArgX (identityBoxedVar platform newtypes expr) expr parInfo

parcCallArgX :: Maybe (TName,VarInfo) -> Expr -> ParamInfo -> Parc (Maybe Expr, Expr)
parcCallArgX boxedVar expr parInfo
  = case (expr, parInfo) of
      (Var tname info, Borrow) | infoIsRefCounted info
        -> do drop <- useTNameBorrowed tname
              return (drop, expr)
      (Var _ _, Borrow)
        -> return (Nothing, expr)
      (_, Borrow) | Just (tname,info) <- boxedVar, infoIsRefCounted info
        -> do drop <- useTNameBorrowed tname
              return (drop, expr)
      _ -> do expr' <- parcExpr expr
              return (Nothing, expr')

-- | A variable whose boxed form is the value itself (`int` or a regular datatype), so boxing it allocates nothing:
-- its box is passed borrowed just as the variable is, with no dup before the call and no drop of the box after it.
identityBoxedVar :: Platform -> Newtypes -> Expr -> Maybe (TName,VarInfo)
identityBoxedVar platform newtypes expr
  = case expr of
      App (Var btname _) [Var tname info]
        | getName btname == nameBox && isBoxIdentity (getBoxForm' platform newtypes (typeOf tname))
        -> Just (tname,info)
      _ -> Nothing

varNames :: [Expr] -> [TName]
varNames (Var tn _:exprs) = tn:varNames exprs
varNames (_:exprs) = varNames exprs
varNames _ = []

parcBranches :: [TName] -> [Branch] -> Parc [Branch]
parcBranches scrutinees brs
  = do live <- getLive
       branchFns <- reverseMapM (parcBranch scrutinees live) brs
       ownedScrutinees <- filterM isOwned scrutinees
       markLives ownedScrutinees
       live' <- getLive
       mapM ($ live') branchFns

parcBranch :: [TName] -> Live -> Branch -> Parc (Live -> Parc Branch)
parcBranch scrutinees live (Branch pats guards)
  = do guardFns <- reverseMapM (parcGuard scrutinees pats live) guards
       return $ \c -> Branch pats <$> mapM ($ c) guardFns

parcGuard :: [TName] -> [Pattern] -> Live -> Guard -> Parc (Live -> Parc Guard)
parcGuard scrutinees pats live (Guard test expr)
  = do ownedPats <- map snd <$> filterM (\(s, _) -> isOwned s) (zip scrutinees pats)
       let ownedPvs = bv ownedPats
       let pvs = bv pats
       scoped pvs $ extendOwned ownedPvs $
         do let shapes = inferShapes scrutinees pats  -- create alias map for the pattern
            extendShapes shapes $ -- merge with current alias map
              do (expr', liveInThisBranch) <- isolateWith live $ parcExpr expr
                 -- A guard `test` may reference variables that are not bound by the pattern and
                 -- not used in the branch body (e.g. `... | info.field -> body` where `body` does
                 -- not use `info`). Such variables must stay live into the match so they are not
                 -- dropped before the guard runs (otherwise the guard reads a dropped value -- a
                 -- use-after-free). They are still dropped after the test via `drops` below, which
                 -- is computed from the body-only `liveInThisBranch`.
                 let testFvs = fv test `S.difference` pvs
                 markLives (liveInThisBranch `S.union` testFvs)
                 test' <- withOwned S.empty $ parcExpr test
                 return $ \liveInSomeBranch -> scoped pvs $ extendOwned ownedPvs $ extendShapes shapes $ do
                  let dups = S.intersection ownedPvs liveInThisBranch
                  drops <- filterM isOwned (S.toList $ liveInSomeBranch \\ liveInThisBranch)
                  -- special case for a lazy match in lazy-eval where we do not dup the children (which is unsafe in general) (generated in Kind/Infer/synLazyEval)
                  -- parcTrace $ "parc: scrutinees: " ++ show (map showTName scrutinees) ++ ", drops: " ++ show drops
                  let (dups1,drops1) = case scrutinees of
                                        [lazyName] | hiddenNameStartsWith (getName lazyName) "lazy" && null drops
                                          -> (tnamesEmpty,tnamesEmpty)
                                        _ -> (dups,S.fromList drops)
                  Guard test' <$> parcGuardRC dups1 drops1 expr'

type Dups     = TNames
type Drops    = TNames

-- maps a name to its children
type ShapeMap = M.Map TName ShapeInfo
data ShapeInfo = ShapeInfo{
                   mchildren  :: Maybe TNames,  -- if known, Just of children
                   mconRepr   :: Maybe (ConRepr,Name), -- if known, conRepr; may be Just while mchildren is Nothing in case there is just one constructor (like a tuple)
                   scanFields :: Maybe Int
                 }

parcGuardRC :: Dups -> Drops -> Expr -> Parc Expr
parcGuardRC dups drops body
  = do enable <- allowSpecialize
       rcStats <- optimizeGuard enable dups drops
       return $ maybeStats rcStats body

mchildrenOf :: ShapeMap -> TName -> Maybe TNames
mchildrenOf shapes x
  = case M.lookup x shapes of
      Just (ShapeInfo (Just mchildren) _ _) | not (null mchildren) -> Just mchildren
      _    -> Nothing

childrenOf :: ShapeMap -> TName -> TNames
childrenOf shapes x = fromMaybe S.empty $ mchildrenOf shapes x

conNameOf :: ShapeMap -> TName -> Maybe Name
conNameOf shapes x
  = case M.lookup x shapes of
      Just (ShapeInfo _ (Just (_,cname)) _) -> Just cname
      _    -> Nothing

-- TODO:interaction with borrowed names
-- order invariant:
--  - all dups before drops, and drops before drop-reuses, and,
--  - within drops and dropr-reuses, each are ordered by pattern tree depth: parents must appear before children.
-- note: all drops are "tree" disjoint, none is a parent of another.
optimizeGuard :: Bool {-specialize?-} -> Dups -> Drops -> Parc [Maybe Expr]
optimizeGuard False dups rdrops
  = -- no optimization on dup/drops
    do xdups  <- foldMapM genDup dups
       xdrops <- foldMapM genDrop rdrops
       return (xdups ++ xdrops)

optimizeGuard True {-specialize-} dups rdrops
  = do shapes <- getShapeMap
       optimizeDupDrops shapes dups rdrops


optimizeDupDrops :: ShapeMap -> Dups -> Drops -> Parc [Maybe Expr]
optimizeDupDrops shapes dups0 drops0
  = do (fdups, fdrops) <- fuseDupDrops shapes dups0 drops0
       assertion ("Backend.C.Parc.optimizeDupDrops: intersection not empty: " ++ show (fdups,fdrops))
                 (S.null (S.intersection fdups fdrops)) $
         optimizeDisjoint fdups (S.toList fdrops)
  where
    isDescendentOf shapes parent x
      = let ys = childrenOf shapes parent
        in S.member x ys || any (\c -> isDescendentOf shapes c x) ys

    optimizeDisjoint :: Dups -> [TName] -> Parc [Maybe Expr]
    optimizeDisjoint dups []
      = do foldMapM genDup dups
    -- optimizeDisjoint dups drops | S.null dups  -- todo: do not do this as it will not specialize all drops
    --  = do foldMapM genDrop drops
    optimizeDisjoint dups (y:drops)
      = do  let (yDups, dups')    = S.partition (isDescendentOf shapes y) dups
            let (yDrops, drops')  = L.partition (isDescendentOf shapes y) drops
            rest   <- optimizeDisjoint dups' drops'             -- optimize outside the y tree
            prefix <- mapM genDrop yDrops                       -- todo: these could be decRef as these can never be unique
            spec   <- specializeDrop shapes yDups y          -- specialize the y tree
            return $ rest ++ prefix ++ spec


specializeDrop :: ShapeMap -> Dups -> TName -> Parc [Maybe Expr]
specializeDrop shapes dups v    -- dups are descendents of v
  = do  -- parcTrace ("enter specialize: " ++ show v ++ ", children: " ++ show (mchildrenOf v) ++ ", dups: " ++ show dups)
        xShared <- foldMapM genDup dups         -- for the non-unique branch
        xUnique <- optimizeDupDrops shapes dups (childrenOf shapes v) -- drop direct children in unique branch (note: `v \notin drops`)
        let tp = typeOf v
        isValue <- isJust <$> getValueForm tp
        isDataAsMaybe <- getIsDataAsMaybe tp
        let hasKnownChildren = isJust $ mchildrenOf shapes v
            dontSpecialize   = not hasKnownChildren ||   -- or otherwise xUnique is wrong!
                               isValue || isBoxType tp || isFun tp || isTypeInt tp || isDataAsMaybe

            noSpecialize y   = do xDrop <- genDrop y
                                  return $ xShared ++ [xDrop]
        let isMatched = case M.lookup v shapes of   -- matched against a constructor: its children are all its fields (possibly none)
                          Just (ShapeInfo (Just _) (Just _) _) -> True
                          _                                    -> False
        if isValue && isMatched
            -- A value type has no memory of its own: dropping it drops its fields,
            -- and a matched value names every field as a child.
            -- So its drop is the drop of its children, where each dup'd child cancels against its own drop,
            -- which saves a dup per used field and the out-of-line drop of the value.
            -- This is important for TRMC for the `ctail` value type, and for value types returned from functions.
          then do mftps <- getFieldTypes tp (conNameOf shapes v)
                  case mftps of
                    Nothing -> noSpecialize v
                    Just _  -> return xUnique

          {- else if isBoxType tp
            -- elide drop/dups on boxed types whose elements are not heap allocated
            then case S.toList (childrenOf v) of
                   [x] -> do bx <- getBoxForm (typeOf x)
                             case bx of
                               BoxIdentity -> do parcTrace $ "boxed value that is never heap allocated"
                                                 return []
                               _ -> do parcTrace $ "boxed value with boxform: " ++ show bx
                                       noSpecialize v
                   [] -> do parcTrace $ "no specialize boxed: " ++ show v
                            noSpecialize v
                   _  -> failure $ "Backend.C.Parc: boxed type with more than one child: " ++ show (childrenOf v) -}
          else if dontSpecialize
            -- don't specialize certain primitives
            then do -- parcTrace $ "no specialize: " ++ show v
                    noSpecialize v
            else do -- parcTrace $ "specialize: " ++ show v
                    xDecRef <- genDecRef v
                    let maybeStatsUnit :: [Maybe Expr] -> Expr
                        maybeStatsUnit xs
                          = maybeStats xs exprUnit  -- must be let to match in ParcReuse
                          -- = case catMaybes xs of
                          --    []     -> exprUnit
                          --    exprs  -> makeStats exprs
                    return [Just (makeDropSpecial v (maybeStatsUnit xUnique) (maybeStatsUnit xShared) (maybeStatsUnit [xDecRef]))]

-- Remove dup/drop pairs
fuseDupDrops :: ShapeMap -> Dups -> Drops -> Parc (Dups, Drops)
fuseDupDrops shapes dups drops
  = fuseAliases shapes (dups S.\\ drops) (drops S.\\ dups)

fuseAliases :: ShapeMap -> Dups -> Drops -> Parc (Dups,Drops)
fuseAliases shapes dups drops
  = do newtypes <- getNewtypes
       platform <- getPlatform
       return $ L.foldl' (fuseAlias platform newtypes) (dups,S.empty) (S.toList drops)  -- go through each drop
  where
    fuseAlias :: Platform -> Newtypes -> (Dups,Drops) -> TName -> (Dups,Drops)
    fuseAlias platform newtypes (dups,drops) y
      = case forwardingChild platform newtypes shapes dups y of
          Just child -> -- assertion ("Backend.C.Parc.fuseAlias: not a member? " ++ show (child,dups))
                        --          (S.member child dups) $
                        if S.member child dups
                          then (S.delete child dups, drops)   -- fuse the dup with the alias
                          else (dups, S.insert child drops)   -- use the alias child as that may reveal more shape info for reuse later on (see `parc23.kk`)
          Nothing    -> (dups,S.insert y drops)             -- not (S.member y dups)

-- | Return a dupped name which is a child of the given name
-- if the given name will always forward a drop directly to the child
-- (e.g. because the given name is a box or a newtype).
forwardingChild :: Platform -> Newtypes -> ShapeMap -> Dups -> TName -> Maybe TName
forwardingChild platform newtypes shapes dups y
  = case tnamesList (childrenOf shapes y) of
      [x] -> -- trace ("forwarding child?: " ++ show y ++ " -> " ++ show x) $
             case getValueForm' newtypes (typeOf y) of
               Just ValueOneScan  -- for example `value type maybe<a> { Nothing; Just(val:a) }`
                 -> case findChild x dups of
                      Just x  -> -- trace (" is forwarding: " ++ show y ++ " -> " ++ show x) $
                                 Just x -- y as Just(x)
                      Nothing | isBoxType (typeOf x)
                              -> case tnamesList (childrenOf shapes x) of
                                   [x'] -> case getBoxForm' platform newtypes (typeOf x') of
                                            BoxIdentity
                                              -> Just x' -- findChild x' dups  -- y as Just(x as Box(x'))
                                            _ -> Nothing
                                   _ -> Nothing
                      Nothing -> -- trace (" check box type child: " ++ show (y,x)) $
                                 case getBoxForm' platform newtypes (typeOf x) of
                                   BoxIdentity
                                     -> case tnamesList (childrenOf shapes x) of
                                          [x'] -> Just x' -- findChild x' dups
                                          _    -> Nothing
                                   _ -> Nothing
               Just _  -> Nothing
               Nothing | isBoxType (typeOf y)
                       -> case getBoxForm' platform newtypes (typeOf x) of
                            BoxIdentity -> --trace (" box identity: " ++ show y) $
                                           Just x -- findChild x dups  -- y as Box(x)
                            _ -> Nothing
               _       -> Nothing
      _ -> Nothing
 where
   findChild x dups
     = if (S.member x dups) then Just x else Nothing

inferShapes :: [TName] -> [Pattern] -> ShapeMap
inferShapes scrutineeNames pats
  = M.unionsWith noDup (zipWith shapesOf scrutineeNames pats)
  where
    shapesOf :: TName -> Pattern -> ShapeMap
    shapesOf parent pat
      = case pat of
          PatCon{patConPatterns,patConName,patConRepr,patConInfo}
            -> let scan = conReprScanCount patConRepr
                   -- the slots of an inline array may be null, which only the runtime's generic drop of a block skips,
                   -- so the children of such a constructor are not dropped one by one
                   children = if null (conInfoArrays patConInfo) then Just (tnamesFromList (map patName patConPatterns)) else Nothing
                   shape = ShapeInfo children (Just (patConRepr,getName patConName)) (Just scan)
                   childMap  = M.unionsWith noDup $ map shapesChild patConPatterns
                in M.insert parent shape childMap
          PatVar{patName,patPattern}
            -> let childMap = shapesOf patName patPattern in
               case M.lookup patName childMap of
                  Just shape -> M.insert parent shape childMap   -- same children as parent == patName
                  Nothing -> failure $ "Backend.C.Parc.aliasMap: unbound alias: " ++ show patName
          PatLit _
            -> M.singleton parent (ShapeInfo Nothing Nothing (Just 0))
          PatWild
            -> M.singleton parent (ShapeInfo Nothing Nothing Nothing)

    shapesChild :: Pattern -> ShapeMap
    shapesChild pat
      = case pat of
          PatVar{patName,patPattern}
            -> shapesOf patName patPattern
          PatCon{patConPatterns}
            -> failure $ "Backend.C.Parc.aliasMap: unnamed nested pattern"
          _ -> M.empty

    noDup :: ShapeInfo -> ShapeInfo -> ShapeInfo
    noDup shape1 shape2 = failure $ "Backend.C.Parc.aliasMap.noDup: duplicate pattern names"


mergeShapeInfo :: ShapeInfo -> ShapeInfo -> ShapeInfo   -- prefer most info
mergeShapeInfo (ShapeInfo mchildren1 mci1 mscan1) (ShapeInfo mchildren2 mci2 mscan2)
  = ShapeInfo (mergeMaybe mchildren1 mchildren2) (mergeMaybe mci1 mci2) (mergeMaybe mscan1 mscan2)
  where
    mergeMaybe Nothing y = y
    mergeMaybe x _       = x

--------------------------------------------------------------------------
-- Case normalization
--------------------------------------------------------------------------

caseIsNormalized :: [Expr] -> [Branch] -> Bool
caseIsNormalized exprs branches
  = all isExprVar exprs && all (not . mightAlias) branches
  where isExprVar Var{}   = True
        isExprVar _       = False
        isPatVar PatVar{} = True
        isPatVar _        = False
        mightAlias Branch{branchPatterns}
          = any isPatVar branchPatterns

normalizeCase :: Expr -> Parc Expr
normalizeCase Case{caseExprs, caseBranches}
  = do (vexprs, dgs) <- unzip <$> reverseMapM caseExpandExpr caseExprs
       let brs' = map (normalizeBranch vexprs) caseBranches
       return $ makeLet (catMaybes dgs) (Case vexprs brs')
normalizeCase _
  = failure "Backend.C.Parc.normalizeCase"

-- Generate variable names for scrutinee expressions
caseExpandExpr :: Expr -> Parc (Expr, Maybe DefGroup)
caseExpandExpr x@Var{} = return (x, Nothing)
caseExpandExpr x = do name <- uniqueName "match"
                      let def = DefNonRec (makeDef name x)
                      let var = Var (TName name (typeOf x)) InfoNone
                      return (var, Just def)

normalizeBranch :: [Expr] -> Branch -> Branch
normalizeBranch vexprs br@Branch{branchPatterns, branchGuards}
  = let nameMapping pat new
           = case pat of
               PatVar old pat' -> (Just (old, new), pat')
               _ -> (Nothing, pat)
        (newNames, pats') = unzip $ zipWith nameMapping branchPatterns vexprs
        guards' = catMaybes newNames |~> branchGuards
     in Branch pats' guards'

--------------------------------------------------------------------------
-- Convenience methods for inserting PARC ops
--------------------------------------------------------------------------

useTName :: TName -> Parc (Maybe Expr)
useTName tname
  = do live <- isLive tname
       borrowed <- isBorrowed tname
       markLive tname
       -- parcTrace ("marked live: " ++ show tname)
       if live || borrowed
         then -- trace ("use dup " ++ show tname) $
              genDup tname
         else -- trace ("use nodup " ++ show tname) $
              return Nothing

useTNameBorrowed :: TName -> Parc (Maybe Expr)
useTNameBorrowed tname
  = do live <- isLive tname
       borrowed <- isBorrowed tname
       markLive tname
       -- parcTrace ("marked live: " ++ show tname)
       if not (live || borrowed)
         then -- trace ("use drop " ++ show tname) $
              genDrop tname
         else -- trace ("use nodrop " ++ show tname) $
              return Nothing

-----------------------------------------------------------
-- Optimize boxed reference counting
-----------------------------------------------------------

data BoxForm = BoxIdentity   -- directly in the box itself (`int` or any regular datatype)
             | BoxRaw        -- (possibly) heap allocated raw bits (`int64`)
             | BoxValue      -- (possibly) heap allocated value with scan fields (`maybe<int>`)
             | BoxUnknown
             deriving(Eq,Ord,Enum,Show)

isBoxIdentity BoxIdentity = True
isBoxIdentity _           = False

isBoxIdentityOrUnknown BoxIdentity = True
isBoxIdentityOrUnknown BoxUnknown  = True
isBoxIdentityOrUnknown _           = False

getBoxForm' :: Platform -> Newtypes -> Type -> BoxForm
getBoxForm' platform newtypes tp
  = -- trace ("getBoxForm' of " ++ show (pretty tp)) $
    case getDataDef' newtypes tp of
      Just (DataDefValue (ValueRepr m 0 _)) -- 0 scan fields, m is size in bytes of raw fields
        -> -- trace "  0 scan fields" $
           case extractDataDefType tp of
             Just name
               | name `elem` [nameTpInt, nameTpFieldAddr] ||
                 ((name `elem` [nameTpByte, nameTpInt8, nameTpInt16, nameTpFloat16]) && sizePtr platform > 2) ||
                 ((name `elem` [nameTpChar, nameTpInt32, nameTpMarker, nameTpFloat32]) && sizePtr platform > 4)
                   -> BoxIdentity
             _ -> if m < sizePtr platform   -- for example, `bool`, but not `int64`
                   then BoxIdentity
                   else BoxRaw
      Just (DataDefValue{})
        -> BoxValue
      Just _
        -> BoxIdentity
      Nothing
        -> BoxUnknown

getBoxForm :: Type -> Parc BoxForm
getBoxForm tp
 = do platform <- getPlatform
      newtypes <- getNewtypes
      return $ getBoxForm' platform newtypes tp

-----------------------------------------------------------
-- Optimize boxed reference counting
-----------------------------------------------------------

-- Generate a ref-count drop of a constructor
genDecRef :: TName -> Parc (Maybe Expr)
genDecRef tname
  = do needs <- needsDupDrop (typeOf tname)
       if not needs
         then return Nothing
         else return $ Just $
                        App (Var (TName nameDecRef funTp) (InfoExternal "decref(#1,current_context())"))
                            [Var tname InfoNone]
  where
    funTp = TFun [(nameNil, typeOf tname)] typeTotal typeUnit

needsDupDrop :: Type -> Parc Bool
needsDupDrop tp
  = do info <- getDataInfo tp
       pure $ case info of
         Nothing -> True
         Just info -> needsDupDropData info

isValueType :: Type -> Parc Bool
isValueType tp
  = do dd <- getDataDef tp
       return $ case dd of
         (DataDefValue{}) -> True
         _                -> False

data ValueForm
  = ValueAllRaw   -- just bits
  | ValueOneScan  -- one heap allocated member
  | ValueOther

getValueForm' :: Newtypes -> Type -> Maybe ValueForm
getValueForm' newtypes tp
  = case getDataDef' newtypes tp of
      Just (DataDefValue (ValueRepr _ 0 _)) -> Just ValueAllRaw
      Just (DataDefValue (ValueRepr 0 1 _)) -> Just ValueOneScan
      Just (DataDefValue _)                 -> Just ValueOther
      _                                     -> Nothing

getValueForm :: Type -> Parc (Maybe ValueForm)
getValueForm tp = (`getValueForm'` tp) <$> getNewtypes

getFieldTypes :: Type -> Maybe Name -> Parc (Maybe [Type])
getFieldTypes tp Nothing
  = return Nothing
getFieldTypes tp (Just conName)
  = do mdi <- getDataInfo tp
       case mdi of
         Just di | dataInfoName di == nameOptional -> return Nothing  -- prevent trying to optimize the optional type in specialize above
         Just di -> case filter (\ci -> conName == conInfoName ci) (dataInfoConstrs di) of
                      [con] -> return (Just (map snd (conInfoParams con)))
                      _     -> return Nothing
         Nothing -> return Nothing

-- Generate a dup/drop over a given (locally bound) name
-- May return Nothing if the type never needs a dup/drop (like an `int32` or `bool`)
genDupDrop :: Bool -> TName -> Maybe (ConRepr,Name) -> Maybe Int -> Parc (Maybe Expr)
genDupDrop isDup tname (Just (ConSingleton{},_)) (Just 0)
  = do -- parcTrace $ "drop singleton: " ++ show tname
       return Nothing
genDupDrop isDup tname mbConRepr mbScanCount
  = do let tp = typeOf tname
       mbDi     <- getDataInfo tp
       borrowed <- isBorrowed tname
       -- parcTrace $ "gen dup/drop: " ++ (if (isDup) then "dup" else "drop") ++ " " ++ show tname ++ ": " ++
       --             show (mbDi,mbConRepr,mbScanCount,borrowed)
       if borrowed && not isDup
         then do -- parcTrace $ "  borrowed and drop, " ++ show tname
                 return Nothing
         else let normal = (Just (dupDropFun isDup tp mbConRepr mbScanCount (Var tname InfoNone)))
              in case mbDi of
                Just di -> case (dataInfoDef di, dataInfoConstrs di, snd (getDataRepr di)) of
                             (ddef, [conInfo], [conRepr]) | dataDefIsNormal ddef -- data with just one constructor
                               -> do let scan = conReprScanCount conRepr
                                     -- parcTrace $ "  add scan fields: " ++ show scan ++ ", " ++ show tname
                                     return (Just (dupDropFun isDup tp (Just (conRepr,conInfoName conInfo)) (Just scan) (Var tname InfoNone)))
                             (DataDefValue vr, _, _) | valueReprIsRaw vr
                               -> do -- parcTrace $ ("  value with no scan fields: " ++ show di ++  ", " ++ show tname)
                                     return Nothing  -- value with no scan fields
                             _ -> do -- parcTrace $ "  dup/drop(1), " ++ show tname
                                     return normal
                _ -> do -- parcTrace $ "  dup/drop(2), " ++ show tname
                        return normal


isIsoBox :: Type -> Bool
isIsoBox tp
  = case tp of
      TForall vars t
        -> isIsoBox t
      TApp t ts
        -> isIsoBox t
      TCon c
        -> True
      _ -> False


genDup name  = do genDupDrop True name Nothing Nothing
genDrop name = do shape <- getShapeInfo name
                  genDupDrop False name (mconRepr shape) (scanFields shape)

-- get the dup/drop function
dupDropFun :: Bool -> Type -> Maybe (ConRepr,Name) -> Maybe Int -> Expr -> Expr
dupDropFun False {-drop-} tp (Just (conRepr,_)) (Just scanFields) arg
   | scanFields > 0 && not (conReprIsValue conRepr) && not (isConAsJust conRepr) && not (isBoxType tp) -- drop with known number of scan fields
  = App (Var (TName name coerceTp) (InfoExternal "dropn(#1,#2)")) [arg,makeInt32 (toInteger scanFields)]
  where
    name = nameDrop
    coerceTp = TFun [(nameNil,tp),(nameNil,typeInt32)] typeTotal typeUnit
dupDropFun isDup tp mbConRepr mbScanCount arg
  = App (Var (TName name coerceTp) (InfoExternal ((if isDup then "dup" else "drop") ++ "(#1)"))) [arg]
  where
    name = if isDup then nameDup else nameDrop
    coerceTp = TFun [(nameNil,tp)] typeTotal (if isDup then tp else typeUnit)


-- | is an expression definitely not reference counted?
exprIsNotRefcounted :: Expr -> Parc Bool
exprIsNotRefcounted expr
  = case expr of
      Lit (LitInt i)
        -> return (i >= -8191 && i <= 8191)  -- 14 bits is safe on every platform
      _ -> not <$> needsDupDrop (typeOf expr)



--------------------------------------------------------------------------
-- Utilities for readability
--------------------------------------------------------------------------

reverseMapM :: Monad m => (a -> m b) -> [a] -> m [b]
reverseMapM action args =
  do args' <- mapM action (reverse args)
     return $ reverse args'

-- for mapping over a set and collecting the results into a list.
foldMapM :: (Monad m, Foldable t) => (a -> m b) -> t a -> m [b]
foldMapM f = foldr merge (return [])
  where merge x r = do y <- f x
                       (y:) <$!> r

maybeStats :: [Maybe Expr] -> Expr -> Expr
maybeStats xs expr
  = makeStats (catMaybes xs ++ [expr])



--------------------------------------------------------------------------
-- Parc monad
--------------------------------------------------------------------------

-----------------
-- definitions --

type Owned = TNames
data Env = Env { currentDef :: [Def],
                 prettyEnv :: Pretty.Env,
                 platform  :: Platform,
                 newtypes  :: Newtypes,
                 enableSpec:: Bool,
                 owned     :: Owned,
                 shapeMap  :: ShapeMap,
                 borrowed  :: Borrowed
               }

type Live = TNames
data ParcState = ParcState { uniq :: Int,
                             live :: Live
                           }

type ParcM a = ReaderT Env (State ParcState) a
newtype Parc a = Parc (ParcM a)
  deriving (Functor, Applicative, Monad, MonadReader Env, MonadState ParcState)

instance HasUnique Parc where
  updateUnique f = do { old <- getUniq; modifyUniq f; return old }
  setUnique = setUniq

withEnv :: (Env -> Env) -> Parc a -> Parc a
withEnv = local

getEnv :: Parc Env
getEnv = ask

updateSt :: (ParcState -> ParcState) -> Parc ()
updateSt = modify

getSt :: Parc ParcState
getSt = get

runParc :: Pretty.Env -> Platform -> Newtypes -> Borrowed -> Bool -> Parc a -> Unique a
runParc penv platform newtypes borrowed enableSpecialize (Parc action)
  = withUnique $ \u ->
      let env = Env [] penv platform newtypes enableSpecialize S.empty M.empty borrowed
          st = ParcState u S.empty
          (val, st') = runState (runReaderT action env) st
       in (val, uniq st')

-------------------
-- env accessors --

getCurrentDef :: Parc [Def]
getCurrentDef = currentDef <$> getEnv

withCurrentDef :: Def -> Parc a -> Parc a
withCurrentDef def = withEnv (\e -> e { currentDef = def : currentDef e })

--

getPrettyEnv :: Parc Pretty.Env
getPrettyEnv = prettyEnv <$> getEnv

withPrettyEnv :: (Pretty.Env -> Pretty.Env) -> Parc a -> Parc a
withPrettyEnv f = withEnv (\e -> e { prettyEnv = f (prettyEnv e) })

--

allowSpecialize :: Parc Bool
allowSpecialize = enableSpec <$> getEnv

getNewtypes :: Parc Newtypes
getNewtypes = newtypes <$> getEnv

withNewtypes :: (Newtypes -> Newtypes) -> Parc a -> Parc a
withNewtypes f = withEnv (\e -> e { newtypes = f (newtypes e) })

getPlatform :: Parc Platform
getPlatform = platform <$> getEnv


getOwned :: Parc Owned
getOwned = owned <$> getEnv

updateOwned :: (Owned -> Owned) -> Parc a -> Parc a
updateOwned f = withEnv (\e -> e { owned = f (owned e) })

---------------------
-- state accessors --

getUniq :: Parc Int
getUniq = uniq <$> getSt

modifyUniq :: (Int -> Int) -> Parc ()
modifyUniq f = updateSt (\s -> s { uniq = f (uniq s) })

setUniq :: Int -> Parc ()
setUniq = modifyUniq . const

--

getLive :: Parc Live
getLive = live <$> getSt

modifyLive :: (Live -> Live) -> Parc ()
modifyLive f = updateSt (\s -> s { live = f (live s) })

setLive :: Live -> Parc ()
setLive = modifyLive . const

-----------------------------
-- owned name abstractions --

isOwned :: TName -> Parc Bool
isOwned tn = S.member tn <$> getOwned

isBorrowed :: TName -> Parc Bool
isBorrowed tn | nameIsNil (getName tn) = return False
isBorrowed tn = not <$> isOwned tn

withOwned :: Owned -> Parc a -> Parc a
withOwned = updateOwned . const

extendOwned :: Owned -> Parc a -> Parc a
extendOwned = updateOwned . S.union

-----
extendShapes :: ShapeMap -> Parc a -> Parc a
extendShapes extend
  = withEnv (\e -> e{ shapeMap = M.unionWith mergeShapeInfo extend (shapeMap e) })  -- note: left-biased, prefer extend

getShapeMap :: Parc ShapeMap
getShapeMap = shapeMap <$> getEnv

withShapes :: ShapeMap -> Parc a -> Parc a
withShapes shapes
  = withEnv (\e -> e{ shapeMap = shapes })

getShapeInfo :: TName -> Parc ShapeInfo
getShapeInfo tname
  = do m <- getShapeMap
       return (getShapeInfoOf tname m)

getShapeInfoOf tname m
  = case M.lookup tname m of
      Just shape -> shape
      Nothing    -> (ShapeInfo Nothing Nothing Nothing)

-- | Return borrowing infos for a name. May return the empty list
-- if no borrowing takes place.
getParamInfos :: Name -> Parc [ParamInfo]
getParamInfos name
  = do b <- borrowed <$> getEnv
       case borrowedLookup name b of
         Nothing -> return []
         Just pinfos -> return pinfos


-------------------------------
-- live set abstractions --

-- | Mark local variables as live.
markLive :: TName -> Parc ()
markLive tname
  = unless (isQualified (getName tname))
  $ modifyLive (S.insert tname)

markLives :: Foldable t => t TName -> Parc ()
markLives = mapM_ markLive

forget :: TNames -> Parc ()
forget tns = modifyLive (\\ tns)

isLive :: TName -> Parc Bool
isLive name = S.member name <$> getLive

isolated :: Parc a -> Parc (a, Live)
isolated action
  = do live <- getLive
       x <- action
       live' <- getLive
       setLive live
       return (x, live')

isolated_ :: Parc a -> Parc a
isolated_ action = fst <$> isolated action

isolateWith :: Live -> Parc a -> Parc (a, Live)
isolateWith live action
  = isolated $
    do setLive live
       action

------------------------
-- scope abstractions --

-- | Remove the variables from the live set after the action.
scoped :: TNames -> Parc a -> Parc a
scoped vars action
  = do expr <- action
       forget vars
       return expr

-- | Assume the variables as owned in the scope
-- and insert the necessary drops
-- and remove them from the live set afterwards
ownedInScope :: TNames -> Parc Expr -> Parc Expr
ownedInScope vars action
  = scoped vars $ extendOwned vars $
      do expr <- action
         live <- getLive
         drops <- foldMapM genDrop (vars \\ live)
         return $ maybeStats drops expr

--------------------------------------------------------------------------
-- Tracing
--------------------------------------------------------------------------

parcTraceDoc :: (Pretty.Env -> Doc) -> Parc ()
parcTraceDoc f
 = do pretty <- getPrettyEnv
      parcTrace (show (f pretty))

parcTrace :: String -> Parc ()
parcTrace msg
 = do defs <- getCurrentDef
      trace ("Backend.C.Parc: " ++ show (map defName defs) ++ ": " ++ msg) $
       return ()

----------------

getDataInfo :: Type -> Parc (Maybe DataInfo)
getDataInfo tp
  = do newtypes <- getNewtypes
       return (getDataInfo' newtypes tp)

getIsDataAsMaybe :: Type -> Parc Bool
getIsDataAsMaybe tp
  = do mbDi <- getDataInfo tp
       return $ case mbDi of
                  Just di -> case fst (getDataRepr di) of
                                DataAsMaybe -> True
                                _ -> False
                  Nothing -> False


getDataDef :: Type -> Parc DataDef
getDataDef tp
  = do newtypes <- getNewtypes
       return (case getDataDef' newtypes tp of
                 Just dd -> dd
                 Nothing -> DataDefNormal)


isBoxType :: Type -> Bool
isBoxType (TCon (TypeCon name _))  = name == nameTpBox
isBoxType (TVar _)                 = True
isBoxType (TSyn _ _ tp)            = isBoxType tp
isBoxType (TApp tp _)              = isBoxType tp
isBoxType _                        = False -- trace ("not a box: " ++ show (pretty tp))  False

