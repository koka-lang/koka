-----------------------------------------------------------------------------
-- Copyright 2026, Microsoft Research, Daan Leijen, Tim Whiting.
--
-- This is free software; you can redistribute it and/or modify it under the
-- terms of the Apache License, Version 2.0. A copy of the License can be
-- found in the LICENSE file at the root of this distribution.
-----------------------------------------------------------------------------
-- | Re-express a mutually recursive function group as one self-recursive driver over a GADT, so that mutual tail calls run in constant stack and the passes that only handle self-recursion (TRMC, the C backend's tail calls, the monadic transform) apply to the whole group.
--   The specializer is one of those passes: a function parameter that the whole group passes through becomes a direct parameter of the driver, so the driver is specialized on it (see `liftShared`).
--
--   The encoding
--   ------------
--   A top-level `DefRec {f1..fn}` with `fi : forall<as_i>. (ts_i) -> e W<T_i>` becomes
--
--   > value type @mutrec<es,r>                      -- es: the shared effect vars
--   >   @Call-fi<as_i'>( xs : ts_i, @ev : @type-eq<T_i,r> )   -- one per member
--   >
--   > fun @run<es,r>( @b : @mutrec<es,r> ) : e W<r>
--   >   match @b
--   >     @Call-fi(xs, @ev) -> [[ fi's body ]]       -- one branch per member
--   >
--   > forceinline fun fi<as_i>( xs ) : e W<T_i>
--   >   @run<es,T_i>( @Call-fi(xs, refl<T_i>) )
--
--   * `r` is the only index.
--     It occurs only in the witness field, as the second argument of `@type-eq` (`std/core/types`), so a `@Call-fi` can be built at any index `R` given a witness `@type-eq<T_i,R>`.
--   * The member's value type variables `as_i'` are existentials of its own constructor, so members may differ in result type and in the number, order and instantiation of their type parameters.
--     Only the effect variables must line up across the group; otherwise it is left alone.
--   * `W` is a shared single-argument result constructor, `list` in `zip-even`/`zip-odd`, or the identity, where `W<T> = T`.
--     A real `W` is what lets TRMC see a modulo-cons call (it needs a data type result, not a bare `r`); a group whose leaves do not all rebuild under it falls back to the identity (see `Mode` and `fuseDefRec`).
--   * The wrappers keep the members' signatures, so callers outside the group are unaffected.
--   * A parameter that every member passes through unchanged is not a field but a direct parameter of `@run`, after `@b` (`liftShared`).
--     The type variables of such parameters are shared value parameters of `@mutrec` and `@run`, next to `es`, instead of existentials.
--   * When every member has the same element type `T`, `@run` has no index: `r` is `T` throughout.
--     Every call into `@run` then has the same type arguments, which `Core.Specialize` requires of a self-recursive function.
--
--   When a group is fused
--   ---------------------
--   A call into `@run` that is not a tail call takes the driver's frame, which is larger than a member's, so fusing such a group costs stack.
--   A group is fused when all its sibling calls are tail or modulo-cons calls (mutual tail calls then run in constant stack), or when it lifts a function parameter and has one element type (the specializer can then specialize `@run` on it).
--
--   The rules
--   ---------
--   A *direct call* names a member itself as the callee: `fj(args)` or `fj<targs>(args)`.
--   Any other use of `fj` is a *reference*: a sibling passed as a value, or called through an `@open`, keeps calling its wrapper.
--
--   `[[ body ]]` walks `Let`/`Case` down to the tail leaves of a branch for `@Call-fi(xs, @ev : @type-eq<T_i,r>)`; each leaf has type `W<T_i>` and is rebuilt to `W<r>`:
--
--   (Tail)    a direct sibling call  fj<targs>(args)
--             ~>  @run<es,r>( @Call-fj(args, @ev) )
--             The call's result is the leaf's, so fj's element at `targs` is `T_i`, and `@ev : @type-eq<T_i,r>` is exactly the field type at index `r`.
--             No witness is fabricated, and the call is a bare self-call in tail position.
--   (Leaf)    any other leaf  e : T_i  (with the identity `W`)
--             ~>  @coerce(e, @ev)
--   (Cons)    a wrapper constructor  C<T_i>(.., x : T_i, .., y : W<T_i>, ..)  (real `W`)
--             ~>  C<r>(.., @coerce(x, @ev), .., [[y]], ..)
--             A modulo-cons sibling call `y` thus becomes a (Tail) call in the hole TRMC fills.
--   (NonTail) a direct sibling call anywhere else  fj<targs>(args) : W<T>
--             ~>  @run<es,T>( @Call-fj(args, refl<T>) )
--             This is the wrapper unfolded, at the same type `W<T>`.
--
--   Every rule rewrites a term to one of the same type (the identity `W` reads `W<T> = T`), so the output is checked by `Core.Check` like any other core.
--   Semantically every witness erases to the unit `@TypeEq` and `@coerce` to the identity (`inline "#1"`), and `@run` only ever passes its witness on, so after erasure each branch is the member's body with its sibling calls replaced by calls into `@run` on the same arguments.
--
--   The invariant
--   -------------
--   After this pass no sibling call in syntactic tail position sits under a `@coerce`, at any optimization level: rule (Tail) builds the bare call directly, and rule (Leaf) applies only to what is not a sibling call.
--   The later passes therefore see an ordinary self-recursive function, and the pass depends on no inlining or simplification for its stack guarantee.
--
--   A call that reaches tail position only after later inlining is still wrapped by (NonTail) and (Leaf), as `@coerce(@run<es,T_i>(@Call-fj(args, refl)), @ev)`.
--   `Core.Simplify`'s `@coerce` rule rewrites exactly that term to the (Tail) form; it is an optimization, not part of the guarantee (see `test/cgen/mutrec-inline.kk`).
--
--   Example
--   -------
--   > fun ping( n : int ) : div int
--   >   if n <= 0 then 0 elif n % 2 == 0 then 1 + pong(n - 1) else pong(n - 1)
--   > fun pong( n : int ) : div int
--   >   if n <= 0 then 0 elif n % 2 == 1 then 1 + ping(n - 1) else ping(n - 1)
--
--   becomes
--
--   > value type @mutrec-ping<r>
--   >   @Call-ping( n : int, @ev : @type-eq<int,r> )
--   >   @Call-pong( n : int, @ev : @type-eq<int,r> )
--   >
--   > fun @run-ping<r>( @b : @mutrec-ping<r> ) : div r
--   >   match @b
--   >     @Call-ping(n,@ev) ->
--   >       if n <= 0 then @coerce(0, @ev)                                    // (Leaf)
--   >       elif n % 2 == 0 then
--   >         @coerce(1 + @run-ping<int>(@Call-pong(n - 1, refl)), @ev)       // (Leaf), (NonTail)
--   >       else @run-ping<r>(@Call-pong(n - 1, @ev))                         // (Tail)
--   >     @Call-pong(n,@ev) -> ...                                            // symmetric
--   >
--   > forceinline fun ping( n : int ) : div int = @run-ping<int>(@Call-ping(n, refl))
--   > forceinline fun pong( n : int ) : div int = @run-ping<int>(@Call-pong(n, refl))
--
--   This group has non-tail calls and lifts no function, so `fuseDefRec` leaves it alone; it shows all three rules.
--   `test/cgen/specialize/mutual-fold.kk` is a fused group with non-tail calls and a lifted function.
--
--   `test/cgen/mutrec.kk` covers the remaining shapes: three-member cycles, modulo cons (`zip-even`), existentials and polymorphic recursion, effect-polymorphic members, and handlers/overrides inside the group.
--
--   Runs in `Compile.TypeCheck` right after type checking, after `unreturn` (the walk does not descend through `return` nodes) and the initial simplify (which removes the identity `@open`s around sibling calls; a call under an `@open` is a reference, not a direct call).
-----------------------------------------------------------------------------
module Core.Fusion ( fuseMutRec ) where

import Control.Applicative ( (<|>) )
import Control.Monad      ( guard )
import Data.List          ( elemIndex, nub, sort )
import Data.Maybe         ( fromMaybe )
import qualified Data.Map.Strict as M
import Data.Monoid        ( Any(..) )

import Common.Name
import Common.Range       ( rangeNull )
import Common.Unique      ( HasUnique(..) )
import Common.Syntax      ( Visibility(..), DataKind(..), DataEffect(..), Platform, valueReprNew
                          , DataDef(..), DefSort(..), DefInline(..), ParamInfo(..), noFip, valueReprScanCount )

import Kind.Kind          ( Kind, kindStar, kindFun )
import Kind.Newtypes      ( Newtypes, newtypesLookupAny )
import Type.Assumption    ( Gamma )
import Kind.Repr          ( createDataDefMin )

import Type.Type
import Type.TypeVar       ( Sub, ftv, tvsList, subNew, (|->) )
import Type.Unify         ( matchTypeVars )

import Core.Core
import Core.CoreVar       ( fv, (|~>), defSchemeParts )
import Core.Pretty        ()  -- HasTypeVar instances for Expr/Def (orphan instances)
import Core.TypeEq        ( TypeEq(..), makeTypeEq, isReflWitness )

--------------------------------------------------------------------------
-- The pieces of a fused group
--------------------------------------------------------------------------

-- | How member results relate to the driver's result index `r`: every result is seen as `W<element>` for one shared outer wrapper `W`, `r` indexes the element, and the driver returns `W<r>`.
--   The default `W` is the *identity* (`r` is the whole result and every tail leaf is a single element); a real single-argument wrapper (e.g. `list`) is tried whenever all results share it (`wrapperCandidate`), with `fuseDefRec` falling back to the identity mode if that fails to rebuild.
--   The driver's concrete `W<r>` result is what lets ctail's TRMC engage on a modulo-cons call (it rejects a bare `r`), turning `Cons(x, f(xs))` into `Cons(@coerce(x), @run(..):W<r>)`.
data Mode = Mode
  { modeWrap :: Type -> Type    -- ^ r |-> W<r>   (identity when no wrapper found)
  , modeElem :: Type -> Type    -- ^ W<e> |-> e   (identity when no wrapper found)
  }

identityMode :: Mode
identityMode = Mode id id

-- | What a member's type parameter becomes in the fused group.
data TvRole
  = Exists        -- ^ an existential of the member's `@Call-*` constructor
  | Fills TypeVar -- ^ the argument of this shared (effect or value) parameter of `@mutrec` and `@run`
  deriving Eq

-- | Where a member's parameter goes in the fused group.
data ParamSlot
  = InCall        -- ^ a field of the member's `@Call-*` constructor
  | ToRun TName   -- ^ this lifted parameter of `@run`
  deriving Eq

data Param = Param
  { parName   :: TName
  , parBorrow :: ParamInfo
  , parSlot   :: ParamSlot
  }

-- | One member of the group.
--   It starts as its own type scheme gives it (`memberOf`), then its effect variables are mapped onto the shared ones (`alignMember`), and the parameters the group passes through move to `@run` (`liftShared`).
data Member = Member
  { memName   :: Name
  , memTvs    :: [(TypeVar,TvRole)]  -- ^ the member's own type parameters, in order
  , memParams :: [Param]             -- ^ the member's own parameters, in order
  , memEff    :: Effect
  , memResult :: Type                -- ^ `W<element>`
  , memBody   :: Expr
  }

memExists :: Member -> [TypeVar]
memExists m = [ tv | (tv, Exists) <- memTvs m ]

-- | The parameters stored in the member's `@Call-*` constructor.
memFields :: Member -> [TName]
memFields m = [ parName p | p <- memParams m, parSlot p == InCall ]

-- | A member together with its constructor.
data MemberInfo = MemberInfo
  { miMember :: Member
  , miCon    :: ConInfo       -- ^ its `@Call-*` constructor
  , miRepr   :: ConRepr
  , miTarget :: Type          -- ^ its element type, the first index of its witness
  }

-- | The driver's result index.
data Index
  = Index TypeVar   -- ^ the result index `r`, the last parameter of `@mutrec` and `@run`
  | Uniform Type    -- ^ every member has this element type, so `@run` has no result index

indexType :: Index -> Type
indexType (Index r)    = TVar r
indexType (Uniform tp) = tp

isUniformIndex :: Index -> Bool
isUniformIndex (Uniform _) = True
isUniformIndex (Index _)   = False

-- | A parameter of `@run` after `@b`, lifted out of every member's `@Call-*` constructor.
data LiftedParam = LiftedParam
  { lpName   :: TName
  , lpPassed :: Bool        -- ^ every sibling call passes it through unchanged
  , lpBorrow :: ParamInfo   -- ^ `Borrow` when every member borrows it
  }

data MutRecInfo = MutRecInfo
  { mrDataInfo  :: DataInfo
  , mrType      :: Type            -- ^ @mutrec-*<mrParams>
  , mrEffParams :: [TypeVar]       -- ^ the shared effect parameters
  , mrShared    :: [TypeVar]       -- ^ the shared value parameters: the type variables of the lifted parameters
  , mrLifted    :: [LiftedParam]
  , mrIndex     :: Index
  , mrResultTp  :: Type            -- ^ the driver's result type `W<r>`
  , mrEff       :: Effect          -- ^ the driver's (shared) result effect
  , mrMode      :: Mode
  , mrMembers   :: M.Map Name MemberInfo
  , mrTypeEq    :: TypeEq
  }

-- | The type parameters of `@mutrec` and `@run`.
mrParams :: MutRecInfo -> [TypeVar]
mrParams mr = mrEffParams mr ++ mrShared mr ++ [ r | Index r <- [mrIndex mr] ]

-- | The members after lifting, and the parameters lifted out of their constructors.
data Lifted = Lifted
  { lfMembers :: [Member]
  , lfShared  :: [TypeVar]       -- ^ the shared value parameters
  , lfParams  :: [LiftedParam]
  }

-- | A parameter that every member has: its position in each member, in member order.
type Slot = [Int]

--------------------------------------------------------------------------
-- Entry point
--------------------------------------------------------------------------

-- | Rewrite every mutually recursive top-level `DefRec` group into a GADT driver + wrappers.
--   Returns the synthesized mr types for the caller to append to coreProgTypeDefs.
fuseMutRec :: Gamma -> Newtypes -> Platform -> CorePhase b [TypeDefGroup]
fuseMutRec gamma newtypes platform
  = do defs <- getCoreDefs
       uniq <- unique
       let (defs', typeDefs, uniq') = runFuse gamma newtypes platform uniq defs
       setUnique uniq'
       setCoreDefs defs'
       return typeDefs

-- | Only transform the top-level DefGroups list (never descends into Case/Let bodies), so local/nested recursion is left untouched.
runFuse :: Gamma -> Newtypes -> Platform -> Int -> DefGroups -> (DefGroups, [TypeDefGroup], Int)
runFuse gamma newtypes platform uniq defs
  = case makeTypeEq gamma newtypes of
      Nothing     -> (defs, [], uniq)   -- the witnesses of `std/core/types` are not in scope
      Just typeEq -> foldr (transformGroup typeEq) ([], [], uniq) defs
  where
    transformGroup typeEq dg (accDefs, accTypes, u)
      = case dg of
          DefRec ds | length ds >= 2
            , Just (grps, tdef, u') <- fuseDefRec newtypes platform typeEq u ds
            -> (grps ++ accDefs, tdef : accTypes, u')
          _ -> (dg : accDefs, accTypes, u)

--------------------------------------------------------------------------
-- The transformation
--------------------------------------------------------------------------

-- | Fuse a whole mutually recursive `DefRec` (all members) into one mr type, one `@run` driver, and one wrapper per member.
--   Nothing if a member is not a function or the members' result effects cannot be unified.
--
--   Tries the wrapper mode first (`wrapperCandidate`), falling back to the identity mode if the wrapper rebuild fails on some leaf.
--   The identity mode's rebuild never fails, so this always finds a fusion when one exists.
fuseDefRec :: Newtypes -> Platform -> TypeEq -> Int -> [Def]
                 -> Maybe ([DefGroup], TypeDefGroup, Int)
fuseDefRec newtypes platform typeEq uniq defs
  = build wrapperCandidate <|> build (const identityMode)
  where
    build chooseMode
      = do (mr, uniq') <- makeMutRecInfo newtypes platform typeEq uniq defs chooseMode
           runDef <- makeRunDef mr defs  -- Nothing if a tail leaf cannot be rebuilt at `r`
           -- a call through `@run` that is not a tail call takes a larger frame than the member's own, so a group with such calls is fused only when `@run` is specializable on a function the group passes through
           guard (not (hasNonTailCalls runDef) || (isUniformIndex (mrIndex mr) && any (\lp -> lpPassed lp && isFun (tnameType (lpName lp))) (mrLifted mr)))
           let wrappers = map (makeWrapperDef mr runDef) defs
               -- every direct sibling call enters @run, so @run refers to a wrapper only where a sibling is used as a value; the binding groups follow from that
               runRefs  = map getName (tnamesList (fv (defExpr runDef)))
               groups   | any ((`elem` runRefs) . defName) wrappers = [DefRec (runDef : wrappers)]
                        | otherwise = DefRec [runDef] : map DefNonRec wrappers
           return ( groups
                  , TypeDefGroup [Data (mrDataInfo mr)]
                  , uniq' )

-- | Whether the driver enters itself other than in tail position: rule (NonTail) is the only one that passes a reflexive witness, every tail call passes the branch's own `@ev`.
hasNonTailCalls :: Def -> Bool
hasNonTailCalls runDef
  = getAny (foldMapExpr nonTail (defExpr runDef))
  where
    nonTail e = case e of
      App (TypeApp (Var tn _) _) (App _ fields : _) | getName tn == defName runDef, not (null fields), isReflWitness (last fields) -> Any True
      _ -> Any False

-- | A direct call `f<targs>(args)` to a function that `info` knows, with what `info` gives for it.
--   Core functions take all their arguments at once, so a direct call passes every parameter.
directCall :: (Name -> Maybe a) -> Expr -> Maybe (a,[Type],[Expr])
directCall info expr
  = case expr of
      App (TypeApp (Var tn _) targs) args -> hit tn targs args
      App (Var tn _) args                 -> hit tn [] args
      _                                   -> Nothing
  where
    hit tn targs args = do x <- info (getName tn)
                           Just (x, targs, args)

--------------------------------------------------------------------------
-- The group's type
--------------------------------------------------------------------------

{- The mr value type: one constructor per member, over a single result index `r`.
   A member's own type parameters become existentials; the extra witness field records how that member's result relates to `r`.

   value type @mutrec-f<a,r>              -- `a` shared via the effect, `r` the index
     @Call-f<>( x : a, n : int,  @ev : @type-eq<int,r> )
     @Call-g<b>( s : b,          @ev : @type-eq<list<b>,r> )   -- b existential

   Nothing if a member is not a function, or the members' result effects cannot be unified (`@run` needs one effect).
-}
makeMutRecInfo :: Newtypes -> Platform -> TypeEq -> Int -> [Def] -> ([Type] -> Mode) -> Maybe (MutRecInfo, Int)
makeMutRecInfo newtypes platform typeEq uniq0 defs chooseMode
  = do members0 <- mapM memberOf defs
       let (sharedEff, resultIdx, driverEff, uniq1) = sharedEffects uniq0 (head members0)
       aligned <- mapM (alignMember sharedEff driverEff) members0
       let (lifted, uniq) = liftShared uniq1 aligned
           members = lfMembers lifted
           mode    = chooseMode (map memResult members)
           targets = map (modeElem mode . memResult) members
           index   = if isUniform members targets then Uniform (head targets) else Index resultIdx
           params  = sharedEff ++ lfShared lifted ++ [ r | Index r <- [index] ]
           name    = makeHiddenTypeName "mutrec" (memName (head members))
           mrTp    = TApp (TCon (TypeCon name (paramsKind params))) (map TVar params)
           cons0   = [ callCon name params mrTp tag (newHiddenName "ev", teqType typeEq target (indexType index)) m
                     | (tag, m, target) <- zip3 [1..] members targets ]
       (ddef, cons) <- valueDataDef newtypes platform name cons0
       let dataInfo = mutRecDataInfo name params ddef cons
       return ( MutRecInfo { mrDataInfo  = dataInfo
                           , mrType      = mrTp
                           , mrEffParams = sharedEff
                           , mrShared    = lfShared lifted
                           , mrLifted    = lfParams lifted
                           , mrIndex     = index
                           , mrResultTp  = modeWrap mode (indexType index)
                           , mrEff       = driverEff
                           , mrMode      = mode
                           , mrMembers   = M.fromList [ (memName m, MemberInfo m con (getConRepr dataInfo con) target)
                                                      | (m, con, target) <- zip3 members cons targets ]
                           , mrTypeEq    = typeEq }
              , uniq )

-- | A member as its own type scheme gives it: every type parameter is an existential.
memberOf :: Def -> Maybe Member
memberOf d
  = do (tvs, args, eff, res, body) <- defSchemeParts d
       return Member { memName   = defName d
                     , memTvs    = [ (tv, Exists) | tv <- tvs ]
                     , memParams = [ Param a b InCall | (a,b) <- zip args (defParamInfos d ++ repeat Own) ]
                     , memEff    = eff
                     , memResult = res
                     , memBody   = body }

-- | A member's type parameters that occur in its effect, in order of occurrence.
effectTvs :: Member -> [TypeVar]
effectTvs m = [ tv | tv <- tvsList (ftv (memEff m)), tv `elem` map fst (memTvs m) ]

-- | Substitute in the types of a member's parameters.
substParams :: Sub -> [Param] -> [Param]
substParams sub ps = [ p{ parName = TName (getName (parName p)) (sub |-> tnameType (parName p)) } | p <- ps ]

-- | The shared effect parameters (the first member's effect variables, renamed), a result index `r`, and the driver's effect.
--   New type variables take their ids from the module's unique counter, so they cannot collide with any other type variable of the module.
sharedEffects :: Int -> Member -> ([TypeVar], TypeVar, Effect, Int)
sharedEffects uniq m
  = let effTvs = effectTvs m
        shared = [ TypeVar (uniq + i) (typevarKind tv) Bound | (i,tv) <- zip [0..] effTvs ]
        index  = TypeVar (uniq + length effTvs) kindStar Bound
    in (shared, index, subNew (zip effTvs (map TVar shared)) |-> memEff m, uniq + length effTvs + 1)

-- | Map a member's effect variables onto the shared parameters, by position and kind; its other type parameters stay existentials.
--   Nothing when its effect then differs from the driver's.
alignMember :: [TypeVar] -> Effect -> Member -> Maybe Member
alignMember sharedEff driverEff m
  = do let effTvs = effectTvs m
           sub    = subNew (zip effTvs (map TVar sharedEff))
       guard (map typevarKind effTvs == map typevarKind sharedEff)
       guard (eqType (orderEffect (sub |-> memEff m)) (orderEffect driverEff))
       return m{ memTvs    = [ (tv, maybe role Fills (lookup tv (zip effTvs sharedEff))) | (tv, role) <- memTvs m ]
               , memParams = substParams sub (memParams m)
               , memEff    = driverEff
               , memResult = sub |-> memResult m
               , memBody   = sub |-> memBody m }

-- | Whether the group has one element type, so that every call into `@run` has the same type arguments, which `Core.Specialize` requires of a self-recursive function it specializes.
--   An element type that mentions a member's existentials is that member's own.
isUniform :: [Member] -> [Type] -> Bool
isUniform members targets
  = all (eqType (head targets)) targets
    && and [ null [ v | v <- tvsList (ftv target), v `elem` memExists m ] | (m, target) <- zip members targets ]

-- | Each shared parameter keeps its own kind: the result index is `*`, an effect parameter is `E`.
paramsKind :: [TypeVar] -> Kind
paramsKind = foldr (\tv k -> kindFun (typevarKind tv) k) kindStar

-- | A member's `@Call-*` constructor: its stored parameters and its witness field, over the member's existentials.
--   An interface prints a constructor's type without hidden parameter names, and the C backend names pattern fields from that type, so a hidden field takes the positional name that both sides derive for an unnamed field.
callCon :: Name -> [TypeVar] -> Type -> Int -> (Name,Type) -> Member -> ConInfo
callCon typeName params mrTp tag witness m
  = let fields = [ (if isHiddenName name then newFieldName i else name, tp)
                 | ((name,tp),i) <- zip ([ (getName a, tnameType a) | a <- memFields m ] ++ [witness]) [1..] ]
    in ConInfo { conInfoName          = makeHiddenName "Call" (memName m)
               , conInfoTypeName      = typeName
               , conInfoForalls       = params
               , conInfoExists        = memExists m
               , conInfoParams        = fields
               , conInfoType          = tForall (params ++ memExists m) (TFun fields typeTotal mrTp)
               , conInfoTypeSort      = Inductive
               , conInfoRange         = rangeNull
               , conInfoParamRanges   = map (const rangeNull) fields
               , conInfoParamVis      = map (const Public) fields
               , conInfoSingleton     = False
               , conInfoOrderedParams = fields
               , conInfoValueRepr     = valueReprNew 0 0 0
               , conInfoLazy          = Nothing
               , conInfoTag           = tag
               , conInfoVis           = Private
               , conInfoDoc           = ""
               }

-- | The value representation of the mr type, with the constructors' field orders.
--   A group has at least two members and every constructor has a witness field, so the value type needs a tag field.
--   A value type's constructors that mix raw and scan fields must have equal scan counts, so they are padded to the largest; Nothing if the type still is not a value type.
valueDataDef :: Newtypes -> Platform -> Name -> [ConInfo] -> Maybe (DataDef, [ConInfo])
valueDataDef newtypes platform typeName cons
  = do (ddef, cons1) <- make 0
       case ddef of
         DataDefValue _ -> return (ddef, cons1)
         _ -> do (ddef2, cons2) <- make (maximum (0 : map (valueReprScanCount . conInfoValueRepr) cons1))
                 case ddef2 of
                   DataDefValue _ -> return (ddef2, cons2)
                   _              -> Nothing
  where
    make minScan = createDataDefMin noEmit noEmit (\n -> Just (newtypesLookupAny n newtypes)) platform
                     typeName True False Inductive 1 minScan (DataDefValue (valueReprNew 0 0 0)) cons
    noEmit _ = Just ()

mutRecDataInfo :: Name -> [TypeVar] -> DataDef -> [ConInfo] -> DataInfo
mutRecDataInfo typeName params ddef cons
  = DataInfo { dataInfoSort    = Inductive
             , dataInfoName    = typeName
             , dataInfoKind    = paramsKind params
             , dataInfoParams  = params
             , dataInfoConstrs = cons
             , dataInfoRange   = rangeNull
             , dataInfoDef     = ddef
             , dataInfoEffect  = DataNoEffect
             , dataInfoIsRec   = False
             , dataInfoVis     = Private
             , dataInfoDoc     = ""
             }

--------------------------------------------------------------------------
-- Lifting the parameters the whole group passes through
--------------------------------------------------------------------------

{- A parameter that every member has becomes a direct parameter of `@run` instead of a field of each `@Call-*`.
   A field of `@Call-*` has the type of a constructor field, so a value of a type variable is boxed in it, while a direct parameter takes the type that `Core.Specialize` gives `@run` (an unboxed `int64` accumulator in a fold).
   And a parameter that every sibling call passes through unchanged is then in the same position in every recursive call of `@run`, so `Core.Specialize`'s rule for self-recursive functions applies to it.

   fun bfold( t : tree<k>, acc : a, f : (a,k) -> a ) : a            -- calls fold-node(ks, acc', f)
   fun fold-node( ks : list<tree<k>>, acc : a, f : (a,k) -> a ) : a  -- calls bfold(k, acc, f), fold-node(kk, acc', f)
   ~>
   fun @run<k,a>( @b : @mutrec<k,a>, @lifted@0 : (a,k) -> a, @lifted@1 : a ) : a

   The lifted slots are the passed-through ones (`passedSlots`, as `f`) and the parameters of the same name in every member (`namedSlots`, as `acc`).
   When lifting fails for the parameters of the same name, only the passed-through ones are lifted; when it fails for those, nothing is.
-}
liftShared :: Int -> [Member] -> (Lifted, Int)
liftShared uniq members
  = fromMaybe (Lifted members [] [], uniq) $
    (if null named then Nothing else liftSlots uniq members (lifts True passed ++ lifts False named))
    <|> (if null passed then Nothing else liftSlots uniq members (lifts True passed))
  where
    passed = passedSlots members
    named  = namedSlots members passed
    lifts isPassed slots = [ (slot, isPassed) | slot <- slots ]

-- | The direct calls to members in a member's body, with the callee's index.
siblingCalls :: [Member] -> Member -> [(Int,[Type],[Expr])]
siblingCalls members m
  = foldMapExpr (maybe [] (: []) . directCall (`elemIndex` map memName members)) (memBody m)

-- | The names of a member's parameters.
paramNames :: Member -> [Name]
paramNames m = map (getName . parName) (memParams m)

-- | The slots that every direct sibling call, in any position, fills with the caller's own parameter of the slot.
--   A call relates the caller's parameter it passes on to the callee's slot it fills; a class of related slots qualifies when it has one slot per member and every call respects it.
passedSlots :: [Member] -> [Slot]
passedSlots members
  = filter respected [ map snd (sort c) | c <- slotClasses edges, sort (map fst c) == [0 .. n-1] ]
  where
    n     = length members
    calls = map (siblingCalls members) members
    names = map paramNames members
    edges = [ ((i,t),(j,s)) | i <- [0 .. n-1], (j,_,args) <- calls !! i
                            , (s, Var tn _) <- zip [0..] args
                            , Just t <- [elemIndex (getName tn) (names !! i)] ]
    respected slot = and [ passes (args !! (slot !! j)) (names !! i !! (slot !! i)) | i <- [0 .. n-1], (j,_,args) <- calls !! i ]
    passes arg x = case arg of
                     Var tn _ -> getName tn == x
                     _        -> False

-- | The parameters of one name in every member, other than the passed-through slots.
namedSlots :: [Member] -> [Slot] -> [Slot]
namedSlots members passed
  = [ slot | x <- nub (paramNames (head members))
           , Just slot <- [mapM (slotNamed x) members]
           , and [ t `notElem` map (!! i) passed | (i,t) <- zip [0..] slot ] ]
  where
    slotNamed x m = case [ t | (t,y) <- zip [0..] (paramNames m), y == x ] of
                      [t] -> Just t
                      _   -> Nothing

-- | Lift the given slots, each with whether it is passed through.
--   The types of a slot must agree across the members up to a renaming of their type variables; those type variables become shared value parameters of `@mutrec` and `@run`, and no longer existentials.
liftSlots :: Int -> [Member] -> [(Slot,Bool)] -> Maybe (Lifted, Int)
liftSlots uniq members slots
  = do let paramsOf i = [ memParams (members !! i) !! (slot !! i) | (slot,_) <- slots ]
           typesOf i  = map (tnameType . parName) (paramsOf i)
           firstTvs   = [ tv | tv <- memExists (head members), tv `elem` tvsList (ftv (typesOf 0)) ]
           shared     = [ TypeVar (uniq + k) (typevarKind tv) Bound | (k,tv) <- zip [0..] firstTvs ]
           toShared   = zip firstTvs shared
           lifted     = [ LiftedParam { lpName   = TName (toUniqueName (uniq + length firstTvs + k) (newHiddenName "lifted")) tp
                                      , lpPassed = isPassed
                                      , lpBorrow = if all ((== Borrow) . parBorrow . (!! k) . paramsOf) [0 .. length members - 1] then Borrow else Own }
                        | (k, tp, (_,isPassed)) <- zip3 [0..] (subNew [ (v, TVar w) | (v,w) <- toShared ] |-> typesOf 0) slots ]
       renames <- mapM (\i -> shareTvs toShared (members !! i) (typesOf i) (typesOf 0)) [0 .. length members - 1]
       guard (all (callsAtShared members renames) [0 .. length members - 1])
       return ( Lifted { lfMembers = [ liftMember rename [ (slot !! i, lpName lp) | ((slot,_),lp) <- zip slots lifted ] m
                                     | (i, m, rename) <- zip3 [0..] members renames ]
                       , lfShared  = shared
                       , lfParams  = lifted }
              , uniq + length firstTvs + length slots )

-- | A member's renaming of its own type variables onto the shared ones, from its slot types `tps` and the first member's `tps0`.
shareTvs :: [(TypeVar,TypeVar)] -> Member -> [Type] -> [Type] -> Maybe [(TypeVar,TypeVar)]
shareTvs toShared m tps tps0
  = do binds <- matchTypeVars (memExists m) tps tps0
       mine  <- mapM (\(v,t) -> case t of
                                  TVar w | Just s <- lookup w toShared -> Just (v,s)
                                  _ -> Nothing) binds
       guard (length (nub (map snd mine)) == length mine && length mine == length toShared)
       return mine

-- | A sibling call with explicit type arguments instantiates the callee's shared type variables at the caller's.
callsAtShared :: [Member] -> [[(TypeVar,TypeVar)]] -> Int -> Bool
callsAtShared members renames i
  = and [ eqType (sub |-> (targs !! k)) (TVar s)
        | (j, targs, _) <- siblingCalls members (members !! i), not (null targs)
        , (v, s) <- renames !! j
        , Just k <- [elemIndex v (map fst (memTvs (members !! j)))] ]
  where
    sub = subNew [ (v, TVar s) | (v,s) <- renames !! i ]

-- | Move a member's parameters at the given positions to the given parameters of `@run`, and rename its shared type variables.
liftMember :: [(TypeVar,TypeVar)] -> [(Int,TName)] -> Member -> Member
liftMember rename toRun m
  = let sub    = subNew [ (v, TVar s) | (v,s) <- rename ]
        params = [ maybe p (\l -> p{ parSlot = ToRun l }) (lookup k toRun) | (k,p) <- zip [0..] (memParams m) ]
        toVar  = [ (x, Var l InfoNone) | Param{ parName = x, parSlot = ToRun l } <- params ]
    in m{ memTvs    = [ (tv, maybe role Fills (lookup tv rename)) | (tv,role) <- memTvs m ]
        , memParams = substParams sub params
        , memResult = sub |-> memResult m
        , memBody   = toVar |~> (sub |-> memBody m) }

-- | The connected components of a relation, as lists of its nodes.
slotClasses :: [((Int,Int),(Int,Int))] -> [[(Int,Int)]]
slotClasses es = foldr add [] es
  where
    add (x,y) comps
      = let (touching, rest) = partitionBy (\c -> x `elem` c || y `elem` c) comps
        in nub (x : y : concat touching) : rest
    partitionBy p xs = (filter p xs, filter (not . p) xs)

--------------------------------------------------------------------------
-- Building the driver and the wrappers
--------------------------------------------------------------------------

-- | `@Call-fi<tyArgs>(argExprs, witness)`.
makeCallApp :: MemberInfo -> [Type] -> [Expr] -> Expr -> Expr
makeCallApp mi tyArgs argExprs witness
  = let con = Con (TName (conInfoName (miCon mi)) (conInfoType (miCon mi))) (miRepr mi)
    in App (TypeApp con tyArgs) (argExprs ++ [witness])

-- | `@run<tyArgs>(callExpr, liftedArgs)`.
makeRunApp :: MutRecInfo -> TName -> [Type] -> Expr -> [Expr] -> Expr
makeRunApp mr runTName tyArgs callExpr liftedArgs
  = let run = Var runTName (InfoArity (length (mrParams mr)) (1 + length (mrLifted mr)))
    in App (TypeApp run tyArgs) (callExpr : liftedArgs)

{- The fused, self-recursive driver: one match branch per member holding that member's body, rebuilt to produce `W<r>` (see `fuseBody`).

   fun @run-f<r>( @b : @mutrec-f<r> ) : <eff> W<r>
     match @b
       @Call-f(x1..xn,@ev) -> <f's body, rebuilt>
       @Call-g(y1..ym,@ev) -> <g's body, rebuilt>
-}
makeRunDef :: MutRecInfo -> [Def] -> Maybe Def
makeRunDef mr members
  = do let params    = mrParams mr
           runName   = makeHiddenName "run" (defName (head members))
           mrTp  = mrType mr
           lifted    = map lpName (mrLifted mr)
           runType   = tForall params (TFun ((newHiddenName "b", mrTp) : [ (getName l, tnameType l) | l <- lifted ])
                                            (mrEff mr) (mrResultTp mr))
           runTName  = TName runName runType
           param     = TName (newHiddenName "b") mrTp
           mis       = [ mrMembers mr M.! defName d | d <- members ]
           -- each step of the driver runs one member's body, so it keeps a fip annotation that all members share
           fips      = [ fip | Def{ defSort = DefFun _ fip } <- members ]
           runFip    = case fips of
                         (fip:rest) | length fips == length members && all (== fip) rest -> fip
                         _ -> noFip
       -- the final branch needs no tag check: no alternatives remain
       branches <- sequence [ makeFusedBranch mr runTName (k == length mis) mi | (k,mi) <- zip [1..] mis ]
       let runBody = addTypeLambdas params (Lam (param : lifted) (mrEff mr) (Case [Var param InfoNone] branches))
       return ( Def { defName      = runName
                    , defType      = runType
                    , defExpr      = runBody
                    , defVis       = Private
                    , defSort      = DefFun (Own : map lpBorrow (mrLifted mr)) runFip
                    , defInline    = InlineNever
                    , defNameRange = rangeNull
                    , defDoc       = ""
                    } )

-- | `@Call-fi(x1..xk,@ev) -> <body producing the driver result W<r>>`, reusing fi's own parameter TNames as the pattern variables (its @Call fields were built from exactly those), plus a fresh binder for the equality witness.
--   Nothing if a tail leaf cannot be rebuilt at `r`.
makeFusedBranch :: MutRecInfo -> TName -> Bool -> MemberInfo -> Maybe Branch
makeFusedBranch mr runTName isLast mi
  = do let callCon = miCon mi
           evType  = teqType (mrTypeEq mr) (miTarget mi) (indexType (mrIndex mr))
           evTName = TName (newHiddenName "ev") evType
           patVars = memFields (miMember mi) ++ [evTName]
           -- the constructor at the driver's own type parameters, without its `forall`, as type inference builds it: a substitution stops at the bound type variables of a pattern, which would otherwise include `mrParams`
           conRho  = TFun (conInfoParams callCon) typeTotal (mrType mr)
           pat = PatCon { patConName     = TName (conInfoName callCon) conRho
                        , patConPatterns = [ PatVar tn PatWild | tn <- patVars ]
                        , patConRepr     = miRepr mi
                        , patTypeArgs    = map snd (conInfoParams callCon)
                        , patExists      = memExists (miMember mi)
                        , patTypeRes     = mrType mr
                        , patConInfo     = callCon
                        , patConSkip     = isLast
                        }
       body <- fuseBody mr runTName mi evTName (memBody (miMember mi))
       return (Branch [pat] [Guard exprTrue body])


--------------------------------------------------------------------------
-- Rebuilding member bodies to produce the driver result `W<r>`
--------------------------------------------------------------------------

-- | Branch body producing the driver result `W<r>`: walk down the control flow (Let/Case) to the tail leaves, rebuilding each one (`rebuildAtR`), and rewrite everything off that path with rule NonTail (`callsToRun`).
--   Nothing if a tail leaf cannot be rebuilt.
fuseBody :: MutRecInfo -> TName -> MemberInfo -> TName -> Expr -> Maybe Expr
fuseBody mr runTName mi evTName = walk
  where
    nonTail = callsToRun mr runTName
    walk expr = case expr of
      Let dgs body -> Let (map nonTailGroup dgs) <$> walk body
      Case ss brs  -> Case (map nonTail ss) <$> mapM walkBranch brs
      _            -> rebuildAtR mr runTName mi evTName expr
    walkBranch (Branch ps gs) = Branch ps <$> mapM (\(Guard g e) -> Guard (nonTail g) <$> walk e) gs
    nonTailGroup dg = case dg of
      DefNonRec d -> DefNonRec (nonTailDef d)
      DefRec ds   -> DefRec (map nonTailDef ds)
    nonTailDef d = d{ defExpr = nonTail (defExpr d) }

-- | A direct call `fj<targs>(args)` to a member of the group.
siblingCall :: MutRecInfo -> Expr -> Maybe (MemberInfo, [Type], [Expr])
siblingCall mr
  = directCall (`M.lookup` mrMembers mr)

-- | `@run<effs,idx>( @Call-fj<effs,idx,exists>(args, witness) )`: the call `fj<targs>(args)` entering the driver at index `idx`, which is well-typed exactly when `witness : @type-eq<fj's element at targs, idx>`.
--   The effect and existential type arguments are read off the call's own `targs`, so a call at a different instantiation (polymorphic recursion, or an effect argument other than the caller's) enters at that instantiation.
--
--   Core omits the type application of a recursive reference within an unannotated group (monomorphic recursion: the call is at the caller's own instantiation).
--   Then the effect arguments are the shared parameters, and the existentials are recovered by matching fj's parameter types against the argument types; Nothing if that does not determine them all.
enterRun :: MutRecInfo -> TName -> MemberInfo -> [Type] -> [Expr] -> Type -> Expr -> Maybe Expr
enterRun mr runTName mj targs args idx witness
  = do (sharedArgs, valArgs) <- if null targs && not (null (memTvs m)) then recovered else explicit
       let runTyArgs = sharedArgs ++ [ idx | Index _ <- [mrIndex mr] ]
       Just (makeRunApp mr runTName runTyArgs (makeCallApp mj (runTyArgs ++ valArgs) fieldArgs witness) liftedArgs)
  where
    m          = miMember mj
    shared     = mrEffParams mr ++ mrShared mr
    slotted    = zip (memParams m) args
    fieldArgs  = [ a | (p,a) <- slotted, parSlot p == InCall ]
    liftedArgs = [ a | lp <- mrLifted mr, (p,a) <- slotted, parSlot p == ToRun (lpName lp) ]
    -- Core fully instantiates a polymorphic reference, so `targs` has one entry per type parameter of the member
    explicit
      = do guard (length targs == length (memTvs m))
           let inst = zip (map snd (memTvs m)) targs
           sharedArgs <- mapM (\s -> lookup (Fills s) inst) shared
           Just (sharedArgs, [ t | (Exists, t) <- inst ])
    recovered
      = do binds <- matchTypeVars (memExists m) (map tnameType (memFields m)) (map typeOf fieldArgs)
           valArgs <- mapM (`lookup` binds) (memExists m)
           Just (map TVar shared, valArgs)

-- | Rewrite every direct sibling call not in tail position (rule NonTail): `fj<targs>(args) : W<T>` becomes `@run<T>( @Call-fj(args, refl<T>) )`, of the same type `W<T>`: the member's wrapper unfolded, so that `@run` is self-recursive by construction.
--   A reference (a sibling passed as a value) keeps naming the wrapper.
callsToRun :: MutRecInfo -> TName -> Expr -> Expr
callsToRun mr runTName = rewriteBottomUp toRun
  where
    toRun expr
      = case siblingCall mr expr of
          Just (mj, targs, args)
            | Just e <- let idx = modeElem (mrMode mr) (typeOf expr)
                        in enterRun mr runTName mj targs args idx (teqRefl (mrTypeEq mr) idx)
            -> e
          _ -> expr

-- | Rebuild one tail leaf of type `W<elem>` into the driver result `W<r>`:
--
--   * rule Tail: a sibling call enters the driver at `r` itself, with the branch's own witness `@ev` (see `enterRun`);
--   * rule Leaf: an element-typed leaf `e` becomes `@coerce(e, @ev)`; with the identity wrapper every remaining leaf is an element;
--   * rule Cons (real wrapper only): a wrapper constructor `C<elem>(..)` is rebuilt as `C<r>(..)`, coercing its element fields and rebuilding its `W<elem>` fields -- so a sibling call in such a field (modulo cons) becomes a rule-Tail call inside `C<r>`, which is what TRMC needs.
--
--   Every subterm off the tail path goes through rule NonTail.
--   Nothing on a leaf a real wrapper cannot rebuild (e.g. an opaque `W<elem>` value): `fuseDefRec` then retries the group with the identity wrapper, where rebuilding never fails.
rebuildAtR :: MutRecInfo -> TName -> MemberInfo -> TName -> Expr -> Maybe Expr
rebuildAtR mr runTName mi evTName = rebuild
  where
    elemTp = miTarget mi                       -- the wrapper element type
    wrapTp = memResult (miMember mi)                       -- W<elemTp>
    identityWrapper = eqType elemTp wrapTp     -- W = id: every leaf is an element
    r      = indexType (mrIndex mr)
    ev     = Var evTName InfoNone
    nonTail = callsToRun mr runTName

    rebuild expr
      | Just (mj, targs, args) <- siblingCall mr expr
      , Just call <- enterRun mr runTName mj targs (map nonTail args) r ev
      = Just call
      | identityWrapper = Just (coerceElem (nonTail expr))
      | otherwise
      = case expr of
          App (TypeApp (Con c repr) [telem]) fields
            | eqType telem elemTp
            -> do fields' <- mapM rebuildField fields
                  Just (App (TypeApp (Con c repr) [r]) fields')
          TypeApp (Con c repr) [telem]              -- nullary wrapper con (e.g. Nil)
            | eqType telem elemTp
            -> Just (TypeApp (Con c repr) [r])
          _ -> Nothing

    coerceElem e = teqCoerce (mrTypeEq mr) elemTp r e ev

    rebuildField f
      | eqType (typeOf f) elemTp       = Just (coerceElem (nonTail f))   -- element -> r
      | eqType (typeOf f) wrapTp       = rebuild f                       -- W<elem> -> W<r>
      | disjointTvs (typeOf f) elemTp  = Just (nonTail f)                -- unaffected
      | otherwise                      = Nothing

    disjointTvs a b = null [ () | x <- tvsList (ftv a), x `elem` tvsList (ftv b) ]

--------------------------------------------------------------------------
-- Choosing the mode
--------------------------------------------------------------------------

-- | Extract the single type argument of a wrapper application `W<elem>`.
wrapperElem :: Type -> Type
wrapperElem (TApp _ [e]) = e
wrapperElem tp           = tp   -- unreachable once a real wrapper is chosen

-- | The wrapper mode candidate: real iff every member's result shares one single-argument outer type constructor `W`.
--   `fuseDefRec` tries this first and falls back to the identity mode if it fails to rebuild -- so this does not need to check for a modulo-cons call itself.
wrapperCandidate :: [Type] -> Mode
wrapperCandidate results
  | sameWrapper = Mode (\r -> TApp (TCon wcon) [r]) wrapperElem
  | otherwise   = identityMode
  where
    wrappers    = [ (w,e) | TApp (TCon w) [e] <- results ]
    sameWrapper = length wrappers == length results
                    && all ((== typeConName wcon) . typeConName . fst) wrappers
    wcon        = fst (head wrappers)

{- Replace a member's body with a `forceinline` call into the driver, keeping its own signature, so external callers are unaffected.
   The driver is entered at `r := this member's element`, so the witness is reflexive.

   forceinline fun g<b>( y1..ym : .. ) : <eff> res
     @run-f<b's effect args, res>(@Call-g<..>(y1..ym, refl))
-}
makeWrapperDef :: MutRecInfo -> Def -> Def -> Def
makeWrapperDef mr runDef member
  = case (defSchemeParts member, M.lookup (defName member) (mrMembers mr)) of
      (Just (tvs, args, eff, res, _), Just mi)
        | let runTName = TName (defName runDef) (defType runDef)
              idx      = modeElem (mrMode mr) res
        , Just runCall <- enterRun mr runTName mi (map TVar tvs) (map (\tn -> Var tn InfoNone) args)
                                   idx (teqRefl (mrTypeEq mr) idx)
        -> member{ defExpr = addTypeLambdas tvs (Lam args eff runCall), defInline = InlineAlways }
      _ -> member
