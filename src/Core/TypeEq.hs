-----------------------------------------------------------------------------
-- Copyright 2026, Microsoft Research, Daan Leijen, Tim Whiting.
--
-- This is free software; you can redistribute it and/or modify it under the
-- terms of the Apache License, Version 2.0. A copy of the License can be
-- found in the LICENSE file at the root of this distribution.
-----------------------------------------------------------------------------
-- | Core terms for the type-equality witnesses of `std/core/types`: the type `@type-eq<a,b>`, the reflexive witness `refl/type-eq`, and the cast `@coerce`.
--   Every witness erases to the unit `@TypeEq` and `@coerce` to the identity.
-----------------------------------------------------------------------------
module Core.TypeEq ( TypeEq(..), makeTypeEq, isReflWitness ) where

import Common.Name
import Common.NamePrim    ( nameTpTypeEq, nameConTypeEq, nameCoerce, nameRefl )
import Kind.Newtypes      ( Newtypes, newtypesLookupAny )
import Type.Type
import Type.TypeVar       ( matchType )
import Type.Assumption    ( Gamma, gammaLookupQ, coreExprFromNameInfo )
import Core.Core

-- | Builders for the witness type, the reflexive witness, and the cast.
data TypeEq = TypeEq
  { teqType   :: Type -> Type -> Type                    -- ^ @type-eq<a,b>
  , teqRefl   :: Type -> Expr                            -- ^ refl<a> : @type-eq<a,a>
  , teqCoerce :: Type -> Type -> Expr -> Expr -> Expr    -- ^ @coerce<a,b>(x,ev) : b
  }

-- | The builders, from the declarations in `std/core/types`; Nothing when they are not in scope.
--   `refl` and `@coerce` carry their declared type schemes, and their type arguments follow those schemes' own binders.
makeTypeEq :: Gamma -> Newtypes -> Maybe TypeEq
makeTypeEq gamma newtypes
  = do dataInfo  <- newtypesLookupAny nameTpTypeEq newtypes
       reflVar   <- declared nameRefl
       coerceVar <- declared nameCoerce
       let tcon        = TypeCon nameTpTypeEq (dataInfoKind dataInfo)
           teqType a b = TApp (TCon tcon) [a,b]
       -- refl : forall<a>. () -> @type-eq<a,a>
       case typeOf reflVar of
         TForall [_] (TFun [] _ _) -> Just ()
         _                         -> Nothing
       -- @coerce : forall<a,b>. (x : a, ev : @type-eq<a,b>) -> b, in either binder order
       coerceArgs <- case typeOf coerceVar of
                       TForall vs@[_,_] (TFun [(_,TVar va),_] _ (TVar vb)) | va /= vb, va `elem` vs, vb `elem` vs
                         -> Just (\a b -> [ if v == va then a else b | v <- vs ])
                       _ -> Nothing
       return TypeEq { teqType   = teqType
                     , teqRefl   = \a -> App (TypeApp reflVar [a]) []
                     , teqCoerce = \a b x ev -> App (TypeApp coerceVar (coerceArgs a b)) [x,ev] }
  where
    declared name = case gammaLookupQ name gamma of
                      [info] -> Just (coreExprFromNameInfo name info)
                      _      -> Nothing

-- | Is a witness reflexive: a `refl/type-eq` call, or a `@TypeEq` at equal indices?
isReflWitness :: Expr -> Bool
isReflWitness w
  = case w of
      App (TypeApp (Var rv _) [_]) []       -> getName rv == nameRefl
      App (TypeApp (Con cn _) [t1,t2]) []   -> getName cn == nameConTypeEq && matchType t1 t2
      TypeApp (Con cn _) [t1,t2]            -> getName cn == nameConTypeEq && matchType t1 t2
      _ -> False
