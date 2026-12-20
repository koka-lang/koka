-----------------------------------------------------------------------------
-- Copyright 2012-2024, Microsoft Research, Daan Leijen.
--
-- This is free software; you can redistribute it and/or modify it under the
-- terms of the Apache License, Version 2.0. A copy of the License can be
-- found in the LICENSE file at the root of this distribution.
-----------------------------------------------------------------------------
module Compile.Build( Build
                      , VFS, noVFS, vfsEmpty, vfsSingleton, vfsFromList, vfsToList
                      , runBuildIO, runBuildMaybe, runBuild

                      , modulesFullBuild
                      , modulesBuild
                      , modulesTypeCheck

                      , modulesResolveDependencies
                      , modulesReValidate
                      , moduleFromSource, moduleFromModuleName

                      , phase, phaseVerbose, phaseTimed
                      , throwError, throwErrorKind
                      , throwOnError, hasBuildError, throwNil
                      , modulesFlushErrors
                      , liftIO

                      , virtualMount
                      , getFlags, getPrettyEnv, getTerminal, getColorScheme
                      , addErrorMessageKind
                      , searchSourceFile
                      , withVFS
                      ) where

import Debug.Trace
import Data.Char
import Data.Maybe
import Data.List
import Data.Either
import Data.IORef
import Control.Exception
import Control.Applicative
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Control.Monad          ( ap, when, foldM )
import qualified Control.Monad.Fail as F
import Control.Concurrent.QSem
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.Chan
import Control.Concurrent
import Platform.FileIO ( doesFileExist )

import Lib.Scc( scc )
import Lib.PPrint
import Platform.Config        ( version, exeExtension, dllExtension, libPrefix, libExtension, pathSep, sourceExtension )
import Common.Syntax          ( Target(..), isPublic, Visibility(..))
import Common.Error
import Common.Failure         ( assertion, HasCallStack, failure )
import Common.File   hiding (getFileTime)
import qualified Common.File as F
import qualified Common.NameMap as M
import Common.ColorScheme
import Common.Range
import Common.NamePrim        (isPrimitiveModule)
import Syntax.Lexeme          (LexImport(..), lexImportNub)
import Syntax.Syntax
import Syntax.Layout          (lexSource)
import Syntax.Parse           (parseProgramFromLexemes, parseDependencies)
import Type.Type
import qualified Type.Pretty as TP
import Type.Assumption        ( Gamma, gammaLookupQ, NameInfo(..) )
import qualified Core.Core as Core
import Core.Parse
import Compile.Options
import Compile.Module
import Compile.TypeCheck      ( typeCheck )
import Compile.Optimize       ( coreOptimize, coreLowerUnsafe )
import Compile.CodeGen        ( codeGen, Link, LinkResult(..), noLink )
import Core.Core (Core(coreProgDefs))
import GHC.IORef (atomicSwapIORef)


{---------------------------------------------------------------
  Concurrently compile a list of root modules.
  All phases are cached and rebuilds from previous modules should
  be efficient.
---------------------------------------------------------------}

-- Builds given a list of root modules (and possibly dependencies)
-- Returns all required modules as compiled in build order.
-- Internally composed of `modulesReValidate` and `modulesBuild`.
modulesFullBuild :: Bool -> [ModuleName] -> [Name] -> [Module] -> [Module] -> Build [Module]
modulesFullBuild rebuild forced mainEntries cachedImports roots
  = do modules <- modulesReValidate rebuild forced cachedImports roots
       modulesBuild mainEntries modules


-- Given a complete list of modules in build order (and main entry points), build them all.
modulesBuild :: [Name] -> [Module] -> Build [Module]
modulesBuild mainEntries modules
  = phaseTimed 2 "build" (\_ -> Lib.PPrint.empty) $                          
    do parsedMap   <- modmapCreate modules
       tcheckedMap <- modmapCreate modules
       optimizedMap<- modmapCreate modules
       codegenMap  <- modmapCreate modules
       linkedMap   <- modmapCreate modules
       let buildOrder = map modName modules
       compiled    <- seqList buildOrder $
                      withTotalWork (workNeeded PhaseLinked modules) $
                      mapConcurrentModules
                       (moduleCompile mainEntries parsedMap tcheckedMap optimizedMap codegenMap linkedMap buildOrder)
                       modules
       -- mapM_ modmapClear [tcheckedMap,optimizedMap,codegenMap,linkedMap]
       return compiled -- modulesFlushErrors compiled
  
-- ppMod m = pretty (modName m) <.> colon <+> list (map (pretty . lexImportName) (modDeps m))
-- traceModDeps msg mods = phaseVerbose 2 (msg ++ ": moddeps: ") (\_ -> vcat (map ppMod mods))

-- Given a complete list of modules in build order, type check them all.
modulesTypeCheck :: [Module] -> Build [Module]
modulesTypeCheck modules
  = phaseTimed 3 "checking" (const Lib.PPrint.empty) $
    do parsedMap   <- modmapCreate modules
       tcheckedMap <- modmapCreate modules
       tchecked    <- withTotalWork (workNeeded PhaseTyped modules) $
                      mapConcurrentModules (moduleTypeCheck parsedMap tcheckedMap) modules
       -- modmapClear tcheckedMap
       return tchecked -- modulesFlushErrors tchecked


-- Given a list of cached modules (`cachedImports`), and a set of root modules (`roots`), return a list of
-- required modules to build the roots in build order, and validated against the
-- file system (so updated sources get rebuild).
-- Can force to rebuild everything (`rebuild`), or give list of specicfic modules that need to be rebuild (`forced`).
--
-- after revalidate, typecheck and build are valid operations.
modulesReValidate :: Bool -> [ModuleName] -> [Module] -> [Module] -> Build [Module]
modulesReValidate rebuild forced cachedImports roots
  = phaseTimed 4 "resolving" (const Lib.PPrint.empty) $
    do -- rootsv    <- modulesValidate roots
       resolved  <- modulesResolveDependencies rebuild forced cachedImports roots
       return resolved -- modulesFlushErrors resolved


-- work units needed to complete a compilation
workNeeded :: ModulePhase -> [Module] -> Int
workNeeded maxPhase modules
  = phaseTotalWork maxPhase * length modules

-- total work units to reach a target phase
phaseTotalWork :: ModulePhase -> Int
phaseTotalWork maxPhase
  = case dropWhile (\(phase,_) -> maxPhase > phase) workAmounts of
      ((phase,n):_) -> n
      _             -> failure "Compile.Build.phaseWork: invalid max phase"
  where
    workAmounts
      = accumulate 0 [PhaseParsed,PhaseTyped,PhaseOptimized,PhaseCodeGen,PhaseLinked]

    accumulate n [] = []
    accumulate n (phase:phases)
      = let m = n + phaseWorkUnit phase
        in (phase,m) : accumulate m phases

-- work for a single step to a target phase
phaseWorkUnit :: ModulePhase -> Int
phaseWorkUnit phase
  = case phase of
      PhaseTyped          -> 2
      PhaseLinked         -> 3
      _                   -> 1


{---------------------------------------------------------------
  Module map
  We build concurrently using `mapConcurrentModules`

  Each module has 5 compilation phases that can be done concurrently with others. The 5 module maps
  (tcheckedMap, optimizedMap, codegenMap, and linkedMap) synchronize between these phases through mvar's.

  - resolve     : Parse each module, or load it from a previously compiled interface file.
                  This can be completely concurrent, but each load leads to more imports that are resolved
                  concurrently in a fixpoint.
                  This produces the user program (`modProgram`), the lexemes (`modLexemes`) and
                  a rangemap (`modRangeMap`).

  - type check  : As soon as the user+pub imports are type checked, a module can be checked as well.
                  This produces the initial core (`modCore`) and the "definitions" (`modDefinitions`)
                  that contain the gamma, kind gamma, etc.

  - optimize    : As soon as the user+pub imports, and the imports due to inline definitions are optimized,
                  the initial core be optimized as well (and use exported inline definitions)
                  This gives final core (updated `modCore`) and exported inline definitions (`modInlines`).
                  Note: optimization cannot be skipped as it also includes essential transformations
                  (like monadic lifting for effectful code).

  - codegen     : As soon as all imports are optimized, (no need to wait for the imports to be codegen'd!)
                  the optimized core can be translated to the backend (.c, .js, etc)

  - link        : As soon as all imports are codegen'd, the generated backend files can
                  be compiled/linked into object files (as they depend on the other's header files, etc).
                  An exe needs to wait until all imports are _linked_ though.
                  This produces an interface file (.kki) and backend object and executable files.
---------------------------------------------------------------}

type ModuleMap = M.NameMap (MVar Module)

-- signal a module is done with a compilation phase and unblock all pending reads.
modmapPut :: ModuleMap -> Module -> Build ()
modmapPut modmap mod
  = seq mod $ liftIO $ putMVar ((M.!) modmap (modName mod)) mod

-- signal a module is done with a compilation phase and unblock all pending reads.
-- only the first call succeeds but subsequent ones will not block (useful for exception handling)
modmapTryPut :: ModuleMap -> Module -> Build Bool
modmapTryPut modmap mod
  = seq mod $ liftIO $ tryPutMVar ((M.!) modmap (modName mod)) mod

-- blocks until a `modmapTryPut` happens (at which point it returns the module definition at that phase).
-- (all further reads are non-blocking)
modmapRead :: HasCallStack => ModuleMap -> ModuleName -> Build Module
modmapRead modmap modname
  = liftIO $ readMVar $! (case M.lookup modname modmap of
                            Just mv -> mv
                            Nothing -> error ("cannot find " ++ showTupled modname ++ " in " ++ show (M.keys modmap)))

-- create an initial module map
modmapCreate :: [Module] -> Build ModuleMap
modmapCreate modules
   = M.fromList <$> mapM (\mod -> do v <- liftIO $ newEmptyMVar
                                     return (modName mod, v)) modules


-- ensure a phase always sets its mvar to guarantee progress
moduleGuard :: ModulePhase -> ModulePhase -> ModuleMap -> (a -> Module) -> (Module -> b)
                -> (Module -> Build a) -> ((Module -> Build b) -> a -> Build b) -> (Module -> Build b)
moduleGuard expectPhase targetPhase modmap fromRes toRes initial action mod0
  = do res <- onBuildException (edone mod0) (initial mod0)
       let mod = fromRes res
       seq mod $ buildFinally (edone mod) $
        if (modPhase mod < expectPhase || modPhase mod >= targetPhase)
          then done mod
          else action done res
  where
    edone mod = seq mod $
                do phaseCompleted targetPhase
                   modmapTryPut modmap mod  -- fails if it was already set
                   return ()

    done mod  = seq mod $
                do modmapPut modmap mod
                   return $! (toRes mod)


modmapClear :: ModuleMap -> Build ()
modmapClear modmap
  = liftIO $ mapM_ (\(_,mvar) -> tryPutMVar mvar moduleZero) (M.toList modmap)

moduleZero = moduleNull nameNil

{---------------------------------------------------------------
  Compile a module (type check, core compile, codegen, and link)
---------------------------------------------------------------}

moduleCompile :: HasCallStack => [Name] -> ModuleMap -> ModuleMap -> ModuleMap -> ModuleMap -> ModuleMap -> [ModuleName] -> Module -> Build Module
moduleCompile mainEntries parsedMap tcheckedMap optimizedMap codegenMap linkedMap buildOrder
  = moduleGuard PhaseCodeGen PhaseLinked linkedMap (\(_,_,mod) -> mod) id
                (moduleCodeGen mainEntries parsedMap tcheckedMap optimizedMap codegenMap)
    $ \done (fullLink,(link,writeIface),mod) ->
     do -- wait for all required imports to be codegen'd
        -- However, for a final exe we need to wait for the imports to be _linked_ as well (so we use linkedMap instead of codegenMap).
        imports0 <- moduleWaitForImports {-fullLink-} True -- with parallel builds in optimized mode we sometimes get permission errors
                                                           -- during C compilation; it seems sometime header file writes are delayed causing
                                                           -- concurrent read errors from a C compile. A fix is to wait for all required
                                                           -- modules recursively to be linked/codegen'd
                                         (if fullLink then linkedMap else codegenMap) [] (modImportNames mod)
        let imports = orderByBuildOrder buildOrder imports0  -- we order for a full link to link object files correctly
        if any (\m -> modPhase m < (if fullLink then PhaseLinked else PhaseCodeGen)) imports
          then done mod  -- dependencies had errors
          else do phaseVerbose (if fullLink then 1 else 2) (if fullLink then "linking" else "link") $
                                \penv -> TP.ppName penv (modName mod) -- <+> text ", imports:" <+> list (map (TP.ppName penv . modName) imports)
                  mbEntry <- pooledIO $ link imports  -- link it! (specifics were returned by codegen)
                  -- write our interface after those of our imports, so an import interface that is
                  -- newer than ours means it was recompiled later (see `validateDependencies`)
                  _ <- moduleWaitForImports False linkedMap [] (modImportNames mod)
                  pooledIO writeIface
                  ftIface <- getFileTime (modIfacePath mod)
                  let mod' = mod{ modPhase = PhaseLinked
                                , modIfaceTime = ftIface
                                , modCore  = case modCore mod of
                                               Just core -> Just $! coreReset core  -- no need anymore for the definitions
                                               Nothing   -> Nothing
                                , modEntry = case mbEntry of
                                              LinkDone -> Nothing
                                              LinkExe exe run -> Just $! seqqTuple2 $ (exe,run) }
                  done mod'


orderByBuildOrder :: HasCallStack => [ModuleName] -> [Module] -> [Module]
orderByBuildOrder buildOrder mods
  = let ordered = -- nubBy (\m1 m2 -> modName m1 == modName m2) $
                  catMaybes (map (\mname -> find (\m -> modName m == mname) mods) buildOrder)
    in -- note: can happen with explicit duplicate imports, like `std/core/types` and `std/core` -- see `std/toc.kk`.
       -- should we fix this?
       -- assertion "Compile.Build.orderByBuildOrder: wrong modules?" (length ordered == length mods)  $
       seqqList $ ordered

{---------------------------------------------------------------
  Code generation (.c,.js)
---------------------------------------------------------------}

moduleCodeGen :: HasCallStack => [Name] -> ModuleMap -> ModuleMap -> ModuleMap -> ModuleMap -> Module -> Build (Bool, (Link, IO ()), Module)
moduleCodeGen mainEntries parsedMap tcheckedMap optimizedMap codegenMap
  = moduleGuard PhaseOptimized PhaseCodeGen codegenMap (\mod -> mod) (\mod -> (False,(noLink,return ()),mod))
                (moduleOptimize parsedMap tcheckedMap optimizedMap) $ \done mod ->
    do -- wait for all required imports to be optimized (no need to wait for codegen!)
       -- trace ("mod import names: " ++ show (modImportNames mod)) (return ())
       imports <- moduleWaitForImports False optimizedMap [] (modImportNames mod)
       if any (\m -> modPhase m < PhaseOptimized) imports
         then done mod
         else do  phaseVerbose 2 "codegen" $ \penv -> TP.ppName penv (modName mod) -- <.> text ": imported:" <+> list (map (pretty . modName) imports)
                  flags <- getFlags
                  term  <- getTerminal
                  let defs    = defsFromModules (mod:imports)  -- todo: optimize by reusing the defs from the compile?
                      inlines = inlinesFromModules imports
                  mbEntry <- getMainEntry (defsGamma defs) mainEntries mod
                  seqIO   <- sequentialIO
                  coreC   <- liftError $ coreLowerUnsafe flags (modCoreUnique mod) (fromJust (modCore mod))
                  link    <- pooledIO $ codeGen term flags seqIO coreC
                                                (defsNewtypes defs) (defsBorrowed defs) (defsKGamma defs) (defsGamma defs)
                                                mbEntry imports mod
                  let mod' = mod{ modPhase = PhaseCodeGen }
                  phaseVerbose 3 "codegen done" $ \penv -> TP.ppName penv (modName mod)
                  done mod'
                  return $! seq mod' $ seqMaybe mbEntry $ (isJust mbEntry,link,mod')


getMainEntry :: Gamma -> [Name] -> Module -> Build (Maybe (Name,Type))
getMainEntry gamma mainEntries mod
  = case find (\name -> qualifier name == modName mod) mainEntries of
      Nothing   -> return Nothing
      Just main -> -- trace ("getMainEntry: " ++ show mainEntries ++ " in " ++ show (modName mod)) $
                   case gammaLookupQ main gamma of
                    [InfoFun{infoType=tp}]
                           -> do return $ Just (main,tp)
                    []     -> do addErrorMessageKind ErrBuild (\penv -> text "unable to find main function:" <+> TP.ppName penv main)
                                 return Nothing
                    [info] -> do addErrorMessageKind ErrBuild (\penv -> text "main function" <+> TP.ppName penv (infoCName info) <+> text "must be a function")
                                 return Nothing
                    _      -> do addErrorMessageKind ErrBuild (\penv -> text "ambiguous main function:" <+> TP.ppName penv main)
                                 return Nothing


-- Import also modules required for checking inlined definitions from direct imports.
moduleWaitForImports :: HasCallStack => Bool -> ModuleMap -> [ModuleName] -> [ModuleName] -> Build [Module]
moduleWaitForImports recurse modmap alreadyDone0 [] = return []
moduleWaitForImports recurse modmap alreadyDone0 importNames
  = do -- wait for imported modules to be compiled
       -- trace ("import names: " ++ show (importNames)) (return ())
       imports <- mapM (modmapRead modmap) importNames
       if not recurse
         then return imports
         else do let alreadyDone = alreadyDone0 ++ importNames
                     extras = nub $ [Core.importName imp | mod <- imports,
                                                           imp <- modCoreImports mod,
                                                           not (Core.importName imp `elem` alreadyDone)]
                 extraImports <- moduleWaitForImports recurse modmap alreadyDone extras
                 return (extraImports ++ imports)


{---------------------------------------------------------------
  Core optimize a module
  (not just optimization, some transformations are essential
  like perceus ref counting etc.)
---------------------------------------------------------------}

moduleOptimize :: HasCallStack => ModuleMap -> ModuleMap -> ModuleMap -> Module -> Build Module
moduleOptimize parsedMap tcheckedMap optimizedMap
  = moduleGuard PhaseTyped PhaseOptimized optimizedMap id id (moduleTypeCheck parsedMap tcheckedMap) $ \done mod ->
     do -- wait for imports to be optimized (and include imports needed for inline definitions)
        imports <- moduleWaitForInlineImports optimizedMap (modImportNames mod)
        if any (\m -> modPhase m < PhaseOptimized) imports
          then done mod  -- dependencies had errors (todo: we could keep going if the import has (previously computed) core?)
          else if modPhase mod == PhaseIfaceLoaded
            then -- an interface has inline definitions that we can now parse
              do  phaseVerbose 3 "inlines" $ \penv -> TP.ppName penv (modName mod) -- <.> text ": imported:" <+> list (map (pretty . modName) imports)
                  case modInlines mod of
                    Right _ -> -- already done
                               done mod{ modPhase = PhaseLinked }
                    Left parse
                      -> do let defs = defsFromModules (mod:imports)  -- todo: optimize by reusing the defs from the type check?
                            case checkError (parse (defsGamma defs)) of
                              Left errs
                                -> done mod{ modPhase = PhaseLinked
                                           , modErrors = mergeErrors errs (modErrors mod)
                                           , modInlines = Right []
                                           }
                              Right (inlines,warns)
                                -> done mod{ modPhase = PhaseLinked
                                           , modErrors = mergeErrors warns (modErrors mod)
                                           , modInlines = Right inlines
                                           }
            else -- core compile
              do  phaseVerbose 2 "optimize" $ \penv -> TP.ppName penv (modName mod) -- <.> text ": imported:" <+> list (map (pretty . modName) imports)
                  flags <- getFlags
                  let defs    = defsFromModules (mod:imports)  -- todo: optimize by reusing the defs from the type check?
                      inlines = inlinesFromModules imports
                  (core,inlineDefs,uniq) <- liftError $ coreOptimize flags (defsNewtypes defs) (defsGamma defs) inlines (fromJust (modCore mod))
                  let mod' = mod{ modPhase   = PhaseOptimized
                                , modCore    = Just $! core
                                , modCoreUnique = uniq
                                , modDefinitions = if showHiddenTypeSigs flags
                                                     then Just $! defsFromCore False core -- update defs so we can see generated ones as well
                                                     else modDefinitions mod
                                , modInlines = Right $! seqqList $ inlineDefs
                                }
                  phaseVerbose 3 "optimize done" $ \penv -> TP.ppName penv (modName mod)
                  done mod'


-- Import also modules required for checking inlined definitions from direct imports.
moduleWaitForInlineImports :: HasCallStack => ModuleMap -> [ModuleName] -> Build [Module]
moduleWaitForInlineImports modmap importNames
  = do -- wait for imported modules to be compiled
       -- trace ("import inline names: " ++ show importNames) (return ())
       imports <- mapM (modmapRead modmap) importNames
       let extras = nub $ [Core.importName imp | mod <- imports, hasInlines (modInlines mod),
                                                  -- consider all of its imports too to ensure we can check its inline definitions
                                                  imp <- modCoreImports mod,
                                                  not (Core.importName imp `elem` importNames)]
       extraImports <- mapM (modmapRead modmap) extras
       return $! seqqList $ (extraImports ++ imports)
  where
    hasInlines (Right []) = False
    hasInlines _          = True


{---------------------------------------------------------------
  Type check a module
---------------------------------------------------------------}

moduleTypeCheck :: HasCallStack => ModuleMap -> ModuleMap -> Module -> Build Module
moduleTypeCheck parsedMap tcheckedMap
  = moduleGuard PhaseParsed PhaseTyped tcheckedMap id id (moduleParse parsedMap) $ \done mod ->
     do -- wait for direct imports to be type checked
        let openDeps = [(lexImportIsOpen imp,lexImportName imp) | imp <- modDeps mod]
        imports <- moduleWaitForPubImports tcheckedMap [] openDeps
        if any (\m -> modPhase m < PhaseTyped) imports
          then done mod  -- dependencies had errors (todo: we could keep going if the import has (previously computed) core?)
          else -- type check
               do flags <- getFlags
                  phase "check" $ \penv -> TP.ppName penv (modName mod) -- <.> text ": imports:" <+> list (map (pretty . modName) imports)
                  let defs     = defsFromModules imports
                      cimports = coreImportsFromModules (modDeps mod) imports
                      program  = fromJust (modProgram mod)
                  case checkError (typeCheck flags defs cimports program) of
                    Left errs
                      -> done mod{ modPhase  = PhaseTypedError
                                 , modErrors = mergeErrors errs (modErrors mod)
                                 }
                    Right ((core,mbRangeMap),warns)
                      -> do let mod' = mod{ modPhase       = PhaseTyped
                                          , modCore        = Just $! core
                                          , modErrors      = mergeErrors warns (modErrors mod)
                                          , modRangeMap    = seqqMaybe mbRangeMap
                                          , modDefinitions = Just $! defsFromCore False core
                                          }
                            phaseVerbose 3 "check done" $ \penv -> TP.ppName penv (modName mod')
                            done mod'


-- Recursively load public imports from imported modules in a fixpoint
moduleWaitForPubImports :: HasCallStack => ModuleMap -> [ModuleName] -> [(Bool,ModuleName)] -> Build [Module]
moduleWaitForPubImports tcheckedMap alreadyDone0 importDeps
  = do -- wait for imported modules to be type checked
       let (importOpen,importNames) = unzip importDeps
       imports0 <- mapM (modmapRead tcheckedMap) importNames
       let imports = zipWith (\isOpen mod -> mod{ modShouldOpen = isOpen }) importOpen imports0
           alreadyDone = alreadyDone0 ++ importNames
           candidates = [(modShouldOpen mod,Core.importName imp)
                        | mod <- imports, imp <- modCoreImports mod,
                          -- import public modules
                          isPublic (Core.importVis imp)
                          -- in a generated main, with @open import <mod>, also import its imports (for `println` for example)
                          || (modShouldOpen mod && Core.isUserImport imp {- don't import `std/core` again -}),
                          not (Core.isCompilerImport imp),
                          not (Core.importName imp `elem` alreadyDone)]
           -- unique by name (opened if any import opens it)
           extras = [(or [isOpen | (isOpen,n) <- candidates, n == name], name) | name <- nub (map snd candidates)]
       if null extras
         then return imports
         else -- trace ("extra imports: " ++ show extras) $
              do extraImports <- moduleWaitForPubImports tcheckedMap alreadyDone extras
                 return (extraImports ++ imports)

-- Return all (user and pub) core imports for a list of user imported modules.
-- (needs the original lexical user imports as well to determine provenance and visibility)
coreImportsFromModules :: [LexImport] -> [Module] -> [Core.Import]
coreImportsFromModules lexImports modules
  = [Core.makeImport (modName mod) ""
      (getProvenance (modName mod))
      (getVisibility (modName mod))
      (case modCore mod of                   -- careful: need to be strict enough or we hang on to the entire "modCore mod" !
        Just core -> Core.coreProgDoc core
        Nothing -> "")
      (getRange (modName mod))
    | mod <- modules ]
  where
    getVisibility modname
      = case find (\imp -> lexImportName imp == modname) lexImports of
          Just imp -> lexImportVis imp
          _        -> Private

    getProvenance modname
      = case find (\imp -> lexImportName imp == modname) lexImports of
          Just imp -> Core.ImportUser
          _        -> Core.ImportPub

    getRange modname
      = case find (\imp -> lexImportName imp == modname) lexImports of
          Just imp -> lexImportNameRange imp
          _        -> rangeNull



{---------------------------------------------------------------
  Parse a module
---------------------------------------------------------------}

moduleParse :: ModuleMap -> Module -> Build Module
moduleParse tparsedMap
  = moduleGuard PhaseLexed PhaseParsed tparsedMap id id return $ \done mod ->
    do  flags <- getFlags
        phase "parse" $ \penv -> text (if verbose flags > 1 || isAbsolute (modSourceRelativePath mod)
                                        then modSourcePath mod
                                        else ".../" ++ modSourceRelativePath mod)
        case checkError (parseProgramFromLexemes (targetPlatformFromFlags flags) (modSource mod) (modLexemes mod)) of
          Left errs
            -> done mod{ modPhase  = PhaseParsedError
                       , modErrors = mergeErrors errs (modErrors mod)
                       }
          Right (prog,warns)
            -> do done mod{ modPhase   = PhaseParsed
                          , modErrors  = mergeErrors warns (modErrors mod)
                          , modProgram = Just $! prog{ programName = modName mod }
                          }


{---------------------------------------------------------------
  Given a set of modules,
  return all required modules in build order
---------------------------------------------------------------}

-- given a root set of modules, and a list of previously loaded modules (for reuse),
-- load- or parse all required modules to compile the root set.
-- needs also `rebuild` and `forced` to know whether re-parse or load from an interface file
-- to determine dependencies
modulesResolveDependencies :: Bool -> [ModuleName] -> [Module] -> [Module] -> Build [Module]
modulesResolveDependencies rebuild forced cached roots
  = do ordered <- -- phaseTimed 0 "resolving" (\tpenv -> list (map (pretty . modName) roots)) $
                  modulesResolveDeps rebuild forced cached roots []
       return ordered

modulesResolveDeps :: Bool -> [ModuleName] -> [Module] -> [Module] -> [Module] -> Build [Module]
modulesResolveDeps rebuild forced cached roots acc
  = do lroots    <- mapConcurrentModules (moduleLoad rebuild forced) roots    -- we can concurrently load (and lex) modules
       let loaded = lroots ++ acc
       -- trace ("resolveDeps: loaded: " ++ show (map modName loaded)) $ return ()
       newimportss <- mapM (addImports (map modName loaded)) lroots
       let newimports = nubBy (\m1 m2 -> modName m1 == modName m2) $ concat newimportss
       
       if (null newimports)
         then do ordered <- toBuildOrder loaded    -- all modules in build order
                 validateDependencies ordered      -- now bottom-up reload also modules whose dependencies have updated
                                                   -- so, we have have optimistically loaded an (previously compiled) interface
                                                   -- for its dependencies, but then discover one of its dependencies has changed,
                                                   -- in which case we need to load from source anyways. (This is still good as any
                                                   -- definitions from the interface etc. will stay even if there are compilation
                                                   -- errors which helps for the IDE.)
         else do phaseVerbose 2 "resolve" $ \penv -> list (map (TP.ppName penv . modName) newimports)
                 modulesResolveDeps rebuild forced cached newimports loaded  -- keep resolving until all have been loaded
  where
    addImports :: [ModuleName] -> Module -> Build [Module]
    addImports loadedNames mod
      = catMaybes <$> mapM addImport (modDeps mod)           
      where
        -- note: we may import `mod` relatively, so it gets resolved to the full `dir/mod`
        -- and thus we need to update the LexImport's as only now we know the full module name 
        -- (after calling moduleFromModuleName)
        addImport :: LexImport -> Build (Maybe Module)
        addImport imp
          = do let impName = lexImportName imp
               mbFound <- checkCached imp impName
               case mbFound of
                 Just res -> return res
                 _        -> do -- let relativeDir = dirname (modSourcePath mod)
                                m <- moduleFromModuleName (modName mod) {- relativeDir -} impName (lexImportNameRange imp)
                                -- trace ("import " ++ show impName ++ " as " ++ show (modName m)) $ return ()
                                mbFound <- checkCached imp (modName m)
                                case mbFound of
                                  Just res -> return res
                                  Nothing  -> return (Just m)

        checkCached :: LexImport -> ModuleName -> Build (Maybe (Maybe Module))
        checkCached imp impName
          = if any (impName==) loadedNames  -- already done?
              then return (Just Nothing)
              else case find (\m -> modName m == impName) cached of   -- do we already have this module cached?
                     Just mod  -> return (Just (Just mod))
                     Nothing   -> return Nothing

-- order the loaded modules in build order (by using scc)
toBuildOrder :: [Module] -> Build [Module]
toBuildOrder modules
  = -- todo: might be faster to check if the modules are already in build order before doing a full `scc` ?
    let deps    = [(modName mod, map lexImportName (modDeps mod)) | mod <- modules]    
        ordered = scc deps
        ungroup [mname]  | Just mod <- find (\m -> modName m == mname) modules  = return [mod]
        ungroup grp      = do throwErrorKind ErrBuild (\penv -> text "recursive imports:" <+> list (map (TP.ppName penv) grp))
                              return []
    in do phaseVerbose 3 "build order" $ \penv -> list (map (\grp -> hsep (map (TP.ppName penv) grp)) ordered)
          -- trace ("toBuildOrder: deps: " ++ show deps) $ return ()
          orderedMods <- concat <$> mapM ungroup ordered
          return orderedMods
          
-- validate that dependencies of a module are not out-of-date
-- modules must be in build order
validateDependencies :: [Module] -> Build [Module]
validateDependencies modules
  = do mods <- foldM validateDependency [] modules
       return (reverse mods)
  where
    validateDependency :: [Module] -> Module -> Build [Module]
    validateDependency visited mod
      = if (modPhase mod < PhaseLexed || null (modDeps mod))
          then return (mod:visited)
          else let imports  = map (\imp -> find (\m -> modName m == lexImportName imp) visited) (modDeps mod)
                   phases   = map (maybe PhaseInit modPhase) imports
                   minphase = minimum phases
                   -- an import was compiled after our (local) interface (in an earlier build)
                   newerImport = modPhase mod >= PhaseIfaceLoaded && null (modLibIfacePath mod) && not (null (modSourcePath mod)) &&
                                 any (\m -> modIfaceTime m > modIfaceTime mod) (catMaybes imports)
               in if (minphase < PhaseIfaceLoaded && -- once IfaceLoaded we are good?
                      minphase < modPhase mod) || newerImport
                    then -- trace ("invalidated: " ++ show (modName mod) ++ show (modPhase mod) ++ " > " ++ show (zip imports phases)) $
                         do mod' <- moduleLoad True [] mod
                            return (mod' : visited)
                    else return (mod : visited)

-- Flush all stored errors to the build monad (and reset stored errors per module)
modulesFlushErrors :: [Module] -> Build [Module]
modulesFlushErrors modules
  = mapM moduleFlushErrors modules

moduleFlushErrors :: Module -> Build Module
moduleFlushErrors mod
  = let errs = modErrors mod
    in -- (if null (errors errs) then id else trace ("flush errors: " ++ show (modPhase mod, modName mod) ++ ", " ++ show errs)) $
       do addErrors errs
          return mod -- keep errors for the IDE diagnostict  -- mod{ modErrors = errorsNil }


{---------------------------------------------------------------
  Parse modules from source, or load from an interface file
  After this, `modDeps` should be valid
---------------------------------------------------------------}

moduleLoad :: Bool -> [ModuleName] -> Module -> Build Module
moduleLoad rebuild forced mod0
  = do mod <- moduleValidate mod0  -- check file times
       let force = (rebuild || modName mod `elem` forced || isErrorPhase (modPhase mod))
       if (modPhase mod >= PhaseLexed) && not force
          then return mod
          else -- trace ("reloading " ++ show (modName mod) ++ ", forced: " ++ show forced) $
               do (mod',errs) <- checkedDefault mod $ -- on error, return the original module
                                 if not (null (modLibIfacePath mod)) && (modIfaceTime mod < modLibIfaceTime mod) && not force
                                   then moduleLoadLibIface mod
                                   else if (modSourceTime mod < modIfaceTime mod) && not force
                                     then do imod <- moduleLoadIface mod
                                             ftInclude <- moduleIncludeTime imod
                                             if (ftInclude < modIfaceTime imod)
                                               then return imod{ modIncludeTime = ftInclude }
                                               else moduleLex mod
                                     else moduleLex mod
                  return mod'{ modErrors = mergeErrors errs (modErrors mod') }




moduleLex :: HasCallStack => Module -> Build Module
moduleLex mod
  = do flags <- getFlags
       phaseVerbose 2 "scan" $ \penv -> text (if verbose flags > 1 || isAbsolute (modSourceRelativePath mod)
                                                  then modSourcePath mod
                                                  else ".../" ++ modSourceRelativePath mod)
       let allowAt = True -- isPrimitiveModule (modName mod) || modSourcePath mod `endsWith` "/@main.kk"
       rawinput <- getFileContents (modSourcePath mod)
       input <- if isLiteralDoc (modSourcePath mod)
                 then expandIncludes (modSourcePath mod) [] False rawinput
                 else return rawinput
       let source  = Source (modSourcePath mod) input
           lexemes = lexSource allowAt (semiInsert flags) id 1 source
       case checkError (parseDependencies (targetPlatformFromFlags flags) source lexemes) of
         Left errs
            -> return mod{ modPhase  = PhaseInit
                         , modErrors = errs
                         , modSource = source
                         }
         Right ((declaredModName,rng,imports),warns)
            -> do penv <- getPrettyEnv
                  let (updirs,err) 
                            = let (dparts,mparts) = (splitName declaredModName,splitName (modName mod))
                              in if not (reverse dparts `isPrefixOf` reverse mparts)
                                  then ("",
                                        errorsSingle $ errorMessageKind ErrStatic rng $
                                                      text "the module name" <+> TP.ppName penv declaredModName <+>
                                                      text "is not a suffix of the expected name" <+> TP.ppName penv (modName mod))
                                  else let updirs = concat ["/.." | _ <- init dparts]
                                      in (updirs,errorsNil)
                              
                      relativeDir 
                            = (dirname (modSourcePath mod) ++ updirs)

                      deps0 = lexImportNub $
                              [LexImport (importFullName imp) (importName imp) (importVis imp) (importOpen imp) (importFullNameRange imp) 
                                | imp <- imports]

                      resolveDep :: LexImport -> Build LexImport
                      resolveDep imp
                        -- Entry modules open roots that are already loaded under
                        -- `importName`. Resolving an absolute root through a path
                        -- with non-identifier components would invent a different
                        -- module name (for example `tmp/nix-shell.../main`).
                        | lexImportIsOpen imp && modSourcePath mod `endsWith` ("@main" ++ sourceExtension)
                            = return imp
                        | otherwise
                        = do mbname <- moduleNameResolve relativeDir (lexImportName imp)
                             case mbname of
                               Just mname -> return (imp{ lexImportName = mname })
                               Nothing    -> throwModuleNotFound declaredModName relativeDir (lexImportNameRange imp) (lexImportName imp)
                                                                                              
                  deps <- mapM resolveDep deps0                       
                  let mod1 = mod{ modPhase   = PhaseLexed
                                , modErrors  = mergeErrors warns err
                                , modSource  = source
                                , modLexemes = lexemes
                                , modDeps    = seqqList $ deps
                                }
                  return mod1
                  

moduleLoadIface :: Module -> Build Module
moduleLoadIface mod
  = do phase "load" $ \penv -> TP.ppName penv (modName mod)
       flags <- getFlags
       (core,parseInlines) <- liftIOError $ parseCore (targetPlatformFromFlags flags) (modIfacePath mod) (modSourcePath mod)
       let modi = modFromIface core parseInlines mod
       -- phase "loaded" $ \penv -> TP.ppName penv (modName modi) <+> text (": " ++ show (modPhase modi))
       return modi
       


moduleLoadLibIface :: Module -> Build Module
moduleLoadLibIface mod
  = do cscheme <- getColorScheme
       phase "load" $ \penv -> TP.ppName penv (modName mod) <+> color (colorInterpreter cscheme) (text "from:") <+> text (modLibIfacePath mod)       
       flags   <- getFlags
       (core,parseInlines) <- liftIOError $ parseCore (targetPlatformFromFlags flags) (modLibIfacePath mod) (modSourcePath mod)
       pooledIO $ copyLibIfaceToOutput flags (modLibIfacePath mod) (modIfacePath mod) core
       -- Use both timestamps: ifacePath for the copy, libIfacePath for the original.
       -- On WASI, setFileTime is a no-op so the copy's mtime won't match the source.
       -- We need to record the lib iface time so moduleValidate doesn't see it as stale.
       ftIface    <- getFileTime (modIfacePath mod)
       ftLibIface <- getFileTime (modLibIfacePath mod)
       return (modFromIface core parseInlines mod){ modIfaceTime = ftIface, modLibIfaceTime = ftLibIface }

modFromIface :: Core.Core -> Maybe (Gamma -> Error () [Core.InlineDef]) -> Module -> Module
modFromIface core parseInlines mod
  =  mod{ modPhase       = case parseInlines of
                             Nothing -> PhaseLinked
                             Just f  -> PhaseIfaceLoaded
        , modErrors      = errorsNil
        , modSource      = sourceNull
        , modDeps        = seqqList $ [LexImport (Core.importName imp) nameNil (Core.importVis imp) False (Core.importNameRange imp) {- @open -}
                                       | imp <- Core.coreProgImports core, not (Core.isCompilerImport imp) ]
        , modCore        = Just $! core
        , modDefinitions = Just $! defsFromCore False core
        , modInlines     = case parseInlines of
                             Nothing -> Right []
                             Just f  -> Left f
        }

copyLibIfaceToOutput :: Flags -> FilePath -> FilePath -> Core.Core -> IO ()
copyLibIfaceToOutput flags libIfacePath ifacePath core  {- core is needed to know imported clibs etc. -}
  = do let withext fname ext = notext fname ++ ext
           force = rebuild flags
       copyTextIfNewer force libIfacePath ifacePath
       case targetFromFlags flags of
        CS    -> do copyBinaryIfNewer force (withext libIfacePath dllExtension) (withext ifacePath dllExtension)
        JS _  -> do copyTextIfNewer force (withext libIfacePath ".mjs") (withext ifacePath ".mjs")
        C _   -> do copyTextIfNewer force (withext libIfacePath ".c") (withext ifacePath ".c")
                    copyTextIfNewer force (withext libIfacePath ".h") (withext ifacePath ".h")
                    let cc = ccomp flags
                    copyBinaryIfNewer force (ccObjFile cc (notext libIfacePath)) (ccObjFile cc (notext ifacePath))
                    mapM_ (\clib -> do let libFile = ccLibFile cc clib
                                       -- todo: only copy if it exists?
                                       copyBinaryIfNewer force (joinPath (dirname libIfacePath) libFile)
                                                               (joinPath (dirname ifacePath) libFile)
                          ) (clibsFromCore flags core)


clibsFromCore :: Flags -> Core -> [String]
clibsFromCore flags core
  = externalImportKeyFromCore (buildType flags) core "library"

csyslibsFromCore :: Flags -> Core -> [String]
csyslibsFromCore flags core
  = externalImportKeyFromCore (buildType flags) core "syslib"


externalImportKeyFromCore :: BuildType -> Core.Core -> String -> [String]
externalImportKeyFromCore buildType core key
  = catMaybes [Core.eimportLookup buildType key keyvals  | keyvals <- externalImportsFromCore core]

externalImportsFromCore :: Core.Core -> [[(String,String)]]
externalImportsFromCore core
  = [imports  | Core.ExternalImport imports _ <- Core.coreProgExternals core]

-- inline include files (`extern import { file ".." }`) of a module; the paths in core are relative to the source
moduleIncludePaths :: Module -> [FilePath]
moduleIncludePaths mod
  = case modCore mod of
      Just core | not (null (modSourcePath mod))
        -> [joinPath (dirname (modSourcePath mod)) path | keyvals <- externalImportsFromCore core, ("include-path",path) <- keyvals]
      _ -> []

moduleIncludeTime :: Module -> Build FileTime
moduleIncludeTime mod
  = maxFileTimes <$> mapM getFileTime (moduleIncludePaths mod)


{---------------------------------------------------------------
  Create initial empty modules
  from a source path (from IDE) or module name (from an import)
---------------------------------------------------------------}

moduleFromSource :: FilePath -> Build Module
moduleFromSource fpath0
  = do let fpath = normalize fpath0
       mbpath <- searchSourceFile "" fpath
       case mbpath of
         Nothing              -> throwFileNotFound fpath
         Just (root,relpath)  -> do let relParts   = splitPath (noexts relpath)
                                        sourcePath = if null root then relpath   -- on wsl2: ("","/@virtual///wsl.localhost/...")
                                                                  else joinPath root relpath
                                    modName <- if isAbsolute relpath || any (not . isValidId) relParts
                                                then case reverse relParts of
                                                        (base:_)  | isValidId base
                                                          -> return (newModuleName base)  -- module may not be found if imported
                                                        _ -> throwErrorKind ErrBuild (\penv -> text ("file path cannot be mapped to a valid module name: " ++ sourcePath))
                                                else return (newModuleName (noexts relpath))
                                    ifacePath <- outputName (moduleNameToPath modName ++ ifaceExtension)                                
                                    moduleValidate $ (moduleCreateInitial modName sourcePath ifacePath ""){ modSourceRelativePath = relpath }
  where
    isValidId :: String -> Bool  -- todo: make it better
    isValidId ""      = False
    isValidId (c:cs)  = (isLower c || c=='@') && all (\c -> isAlphaNum c || c `elem` "_-@") cs


-- todo: after lexing the import modules are always full module names so we
-- should never need to look to the relativeDir again? 
moduleFromModuleName :: ModuleName -> {- FilePath -> -} Name -> Range -> Build Module
moduleFromModuleName parent {- relativeDir -} modName modNameRng
  = -- trace ("moduleFromModuleName: " ++ show modName ++ ", relative dir: " ++ relativeDir) $
    do mbSourceName <- searchSourceFile "" {-relativeDir-} (nameToPath modName ++ sourceExtension)       
       case mbSourceName of
         Just (root,relpath)
            -> do let fullModName = pathToModuleName (notext relpath) -- maybe larger if looked up relatively
                  -- trace ("moduleFromModuleName: found: " ++ show fullModName) $ return ()
                  ifacePath    <- outputName (moduleNameToPath fullModName ++ ifaceExtension)
                  libIfacePath <- searchLibIfaceFile (moduleNameToPath fullModName ++ ifaceExtension)
                  moduleValidate $ (moduleCreateInitial fullModName (joinPath root relpath) ifacePath libIfacePath){ modSourceRelativePath = relpath }
         Nothing
            -> do ifacePath  <- outputName (moduleNameToPath modName ++ ifaceExtension)
                  libIfacePath <- searchLibIfaceFile (moduleNameToPath modName ++ ifaceExtension)                                         
                  ifaceExist <- buildDoesFileExistAndNotEmpty ifacePath
                  if ifaceExist
                    then do cs <- getColorScheme
                            addWarningMessage (warningMessageKind ErrBuild modNameRng (text "interface" <+> color (colorModule cs) (pretty modName) <+> text "found but no corresponding source module"))
                            moduleValidate $ moduleCreateInitial modName "" ifacePath libIfacePath
                    else throwModuleNotFound parent "" modNameRng modName

-- Resolve a potentially relative module name to a full module name
moduleNameResolve :: FilePath -> Name -> Build (Maybe Name)
moduleNameResolve relativeDir modName
  = do -- trace ("moduleNameResolve: " ++ show modName ++ ", relative to: " ++ relativeDir) $ return ()
       mbSourceName <- searchSourceFile relativeDir (nameToPath modName ++ sourceExtension)       
       case mbSourceName of
         Just (root,relpath) -> -- trace (" resolved to: " ++ show (root,relpath)) $
                                return (Just (pathToModuleName (notext relpath)))
         Nothing             -> -- trace (" could not resolve: " ++ show modName) $
                                return Nothing -- modName
    

-- Find a source file and resolve it
-- with a `(root,relpath)` where `relpath` is the minimal module path relative to the include roots.
-- The root is either in the include paths or the full directory for absolute paths.
-- (and absolute file paths outside the include roots always have a single module name corresponding to the file)
-- relativeDir is set when importing from a module so a module name is first resolved relative to the current module
searchSourceFile :: FilePath -> FilePath -> Build (Maybe (FilePath,FilePath))
searchSourceFile relativeDir fname
  = do flags <- getFlags
       -- trace ("search source: " ++ fname ++ " from " ++ concat (intersperse ", " (relativeDir:includePath flags))) $ return ()
       mb <- lookupVFS fname
       case mb of  -- an exact path; otherwise the search below looks in the VFS at each candidate path
         Just _ -> if fname `startsWith` (virtualMount ++ "///") -- just for wsl paths :-( TODO: fix this in general
                     then let (root,relpath) = getMaximalPrefixPath (virtualMount : includePath flags) fname
                          in return $! Just $! if root == virtualMount
                               then ("",fname)     -- maintain wsl2 paths: ("","/@virtual///wsl.localhost/...")
                               else (root,relpath)
                     else return $! Just $! getMaximalPrefixPath (virtualMount : includePath flags) fname
         _      -> -- trace ("searchSourceFile: relativeDir: " ++ relativeDir ++ ", fname: " ++ fname) $
                   do env <- getEnv
                      let inVFS fpath = isJust (vfsFind (envVFS env) (normalize fpath))
                      liftIO $ searchPathsCanonicalIn inVFS [virtualMount] relativeDir (includePath flags) [sourceExtension,sourceExtension++".md"] [] fname

virtualStrip path
  = if path `startsWith` (virtualMount ++ "/") then drop (length virtualMount + 1) path else path

virtualMount
  = "/@virtual"


-- find a pre-compiled libary interface
-- in the future we can support packages as well
searchLibIfaceFile :: FilePath -> Build FilePath  -- can be empty
searchLibIfaceFile fname
  = do flags <- getFlags
       let libIfacePath = joinPaths [localLibDir flags, buildLibVariant flags, fname]  -- lib variant is without a hash
       exist <- buildDoesFileExist libIfacePath
       return (if exist then libIfacePath else "")


{---------------------------------------------------------------
  Validate if modules are still valid (and not out of date
  with respect to its sources)
---------------------------------------------------------------}

moduleValidate :: Module -> Build Module
moduleValidate mod
  = do ftSource   <- getFileTime (modSourcePath mod)
       ftIface    <- getFileTime (modIfacePath mod)
       ftLibIface <- getFileTime (modLibIfacePath mod)
       ftInclude  <- moduleIncludeTime mod
       let stale = (ftSource > modSourceTime mod ||
                    ftIface > modIfaceTime mod ||
                    ftLibIface > modLibIfaceTime mod ||
                    (modIncludeTime mod /= fileTime0 && ftInclude > modIncludeTime mod))
           mod'  = mod{ modSourceTime = ftSource
                      , modIfaceTime  = ftIface
                      , modLibIfaceTime = ftLibIface
                      , modIncludeTime = ftInclude
                      }
       phaseVerbose 3 "validate" $ \penv -> TP.ppName penv (modName mod') <.>
                                            text (": " ++ if stale then "stale, " else "") <.>
                                            text "source:" <+> text (show ftSource) <+>
                                            parens (text "previous :" <+> text (show (modSourceTime mod)))
       if stale
         then return $ moduleReset mod'
         else return mod'

moduleReset :: Module -> Module
moduleReset mod
  = mod{ modPhase = PhaseInit,
         modErrors = errorsNil,
         -- reset fields that are not used by an IDE to reduce memory pressure
         -- leave lexemes, rangeMap, and definitions. todo: maybe don't cache definitions at all?
         modSource = sourceNull,
         modProgram = Nothing,
         modCore    = case modCore mod of
                        Just core -> Just $! coreReset core
                        Nothing   -> Nothing,
         modInlines = Right [],
         modEntry   = Nothing
      }

coreReset :: Core -> Core
coreReset core
  = core{ coreProgDefs = seqqList [defGroupReset dg  | dg <- coreProgDefs core] }
  where
    defGroupReset dg
      = case dg of
          Core.DefRec defs    -> Core.DefRec (seqqList (map defReset defs))
          Core.DefNonRec def  -> Core.DefNonRec (defReset def)
    defReset def
      = def{ Core.defExpr = Core.exprUnit }


{---------------------------------------------------------------
  Helpers
---------------------------------------------------------------}

throwModuleNotFound :: ModuleName -> FilePath -> Range -> Name -> Build a
throwModuleNotFound parent relativeDir range name
  = do flags <- getFlags
       vfs <- envVFS <$> getEnv       
       throwError (\penv -> errorMessageKind ErrBuild range (errorNotFound relativeDir flags colorModule "module" vfs 
                              (pretty name <.> 
                                (if nameIsNil parent 
                                   then Lib.PPrint.empty
                                   else let scheme = colorSchemeFromFlags flags
                                        in space <.> color ColorDefault (parens ( (text "imported from") <+> 
                                                     color (colorModule scheme) (pretty parent))))))
                                )

throwFileNotFound :: FilePath -> Build a
throwFileNotFound name
  = do flags <- getFlags
       vfs <- envVFS <$> getEnv       
       throwError (\penv -> errorMessageKind ErrBuild rangeNull (errorNotFound "" flags colorSource "" vfs (text name)))

errorNotFound :: FilePath -> Flags -> (ColorScheme -> Color) -> [Char] -> VFS -> Doc -> Doc
errorNotFound relativeDir flags clr kind vfs namedoc
  = vcat $ 
      [text ("could not find" ++ (if null kind then "" else (" " ++ kind)) ++ ":") <+> color (clr cscheme) namedoc] ++
      [text "search path:" <+> prettyIncludePath flags (if null relativeDir then [] else [relativeDir])]
      -- ++ (let vfsNames = map (pretty . fst) (vfsToList vfs)
      -- in if null vfsNames then [] else [Lib.PPrint.empty <-> text "virtual    :" <+> align (vcat vfsNames)] )
  where
    cscheme = colorSchemeFromFlags flags

-- name to path preserves '/' while moduleNameToPath uses '_' for '/'
nameToPath :: Name -> FilePath
nameToPath name
  = show name

outputName :: FilePath -> Build FilePath
outputName fpath
  = do flags <- getFlags
       return $ outName flags fpath

ifaceExtension :: FilePath
ifaceExtension
  = sourceExtension ++ "i"




{---------------------------------------------------------------
  Compilation monad
  carries flags and terminal and catches errors
---------------------------------------------------------------}
data VFS = VFS { vfiles :: !(M.Map FilePath (BString,FileTime)) }

vfsFind :: VFS -> FilePath -> Maybe (BString,FileTime)
vfsFind (VFS vfiles) fpath
  = M.lookup fpath vfiles

noVFS :: VFS
noVFS = vfsEmpty

vfsEmpty :: VFS
vfsEmpty = VFS M.empty

vfsSingleton :: FilePath -> BString -> FileTime -> VFS
vfsSingleton fpath content ftime
  = VFS (M.singleton fpath (content,ftime))

vfsFromList :: [(FilePath,(BString,FileTime))] -> VFS
vfsFromList xs
  = VFS (M.fromList xs)

vfsToList :: VFS -> [(FilePath,(BString,FileTime))]  
vfsToList (VFS vfiles)
  = M.toList vfiles

instance Show VFS where
  show (VFS vfiles) = show (map fst (M.toList vfiles))

vfsCompose :: VFS -> VFS -> VFS
vfsCompose (VFS find1) (VFS find2)
  = VFS (M.union find2 find1)  -- left biased: find2 takes precedence


data Build a = Build (Env -> IO a)

data Env = Env { envTerminal :: !Terminal,
                 envFlags    :: !Flags,
                 envVFS      :: !VFS,
                 envModName  :: !ModuleName,     -- for better error reporting
                 envErrors   :: !(IORef Errors), -- we use fresh IORef's if mapping concurrently
                 envWork     :: !Int,            -- total amount of work units to do (usually a phase is 1 unit)
                 envWorkDone :: !(IORef Int),    -- current total of work completed
                 envSemPooled     :: !QSem,      -- limit I/O concurrency
                 envSemSequential :: !QSem       -- limit some I/O to be atomic
               }

-- Execute an action assuming a certain amount of work to be done
withTotalWork :: Int -> Build a -> Build a
withTotalWork total build
  = seq total $ withEnv (\env -> env{ envWork = total }) $
    do env <- getEnv
       old <- liftIO $ atomicSwapIORef (envWorkDone env) 0
       x   <- build
       liftIO $ atomicModifyIORef' (envWorkDone env) (\i -> (i + old,()))
       return x

-- Finishes a target phase unit of work and reports it via the termProgress printer
phaseCompleted :: ModulePhase -> Build ()
phaseCompleted targetPhase = do
  env <- getEnv
  liftIO $ atomicModifyIORef' (envWorkDone env) (\i -> (i + phaseWorkUnit targetPhase, ()))
  progress <- getWorkProgress
  liftIO $ termProgress (envTerminal env) (progress, Just (text (phaseProgress targetPhase)))

-- Gets the work done as a percentage
getWorkProgress :: Build Double
getWorkProgress = do
  env <- getEnv
  workDone <- liftIO $ readIORef (envWorkDone env)
  return ((fromIntegral workDone) / (fromIntegral (envWork env)))


runBuildMaybe :: Terminal -> Flags -> Build (Maybe a) -> IO (Maybe a)
runBuildMaybe term flags action
  = do (mbRes,_) <- runBuildIO term flags False action
       case mbRes of
         Just res -> return res
         Nothing  -> return Nothing

runBuildIO :: Terminal -> Flags -> Bool -> Build a -> IO (Maybe a,Maybe Range)
runBuildIO term flags showM build
  = do res <- runBuild term flags build
       let getErrRange errs  = case reverse (errors errs) of
                                 (err:_) -> Just (getRange err)
                                 _       -> Nothing
       case res of
         Right (x,errs) -> do let erng = getErrRange errs
                              when showM $ showMarker term flags erng
                              mapM_ (termError term) (take (maxErrors flags) (errors errs))
                              return (Just x, getErrRange errs)
         Left errs      -> do let erng = getErrRange errs
                              when showM $ showMarker term flags erng
                              mapM_ (termError term) (take (maxErrors flags) (errors errs))
                              return (Nothing, getErrRange errs)
  where
    -- Show a marker in the interpreter
    showMarker :: Terminal -> Flags -> Maybe Range -> IO ()
    showMarker term flags Nothing = return ()
    showMarker term flags (Just rng)
      = do let c1 = posColumn (rangeStart rng)
               c2 = if (posLine (rangeStart rng) == posLine (rangeStart rng))
                     then posColumn (rangeEnd rng)
                     else c1
           let cscheme = colorSchemeFromFlags flags
           let doc     = color (colorMarker cscheme) (text (replicate (c1 - 1) ' ' ++ replicate 1 {- (c2 - c1 + 1) -} '^'))
           termInfo term doc


runBuild :: Terminal -> Flags -> Build a -> IO (Either Errors (a,Errors))
runBuild term flags cmp
  = do errs <- newIORef errorsNil
       semPooled     <- newQSem (min 64 (max 1 (maxConcurrency flags)))
       semSequential <- newQSem 1
       termProxyDone <- newEmptyMVar
       (termProxy,stop) <- forkTerminal term termProxyDone
       workDone      <- newIORef 0
       finally (runBuildEnv (Env termProxy flags noVFS nameNil errs 0 workDone semPooled semSequential) cmp)
               (do stop
                   readMVar termProxyDone)


-- Fork off a thread to handle output from other threads so it is properly interleaved
forkTerminal :: Terminal -> MVar () -> IO (Terminal, IO ())
forkTerminal term termProxyDone
  = do ch <- newChan
       forkIO (handleOutput ch `finally` putMVar termProxyDone ())
       let termProxy = Terminal (writeChan ch . Just . termError term)
                                (writeChan ch . Just . termTrace term)
                                (writeChan ch . Just . termProgress term)
                                (writeChan ch . Just . termPhase term)
                                (writeChan ch . Just . termInfo term)
       return (termProxy, writeChan ch Nothing)
  where
    handleOutput :: Chan (Maybe (IO ())) -> IO ()
    handleOutput ch
      = do mbf <- readChan ch
           case mbf of
             Nothing -> do return ()
             Just io -> do io `catchAny` \err -> termError term (errorMessageKind ErrGeneral rangeNull (text (show err)))
                           handleOutput ch




runBuildEnv :: Env -> Build a -> IO (Either Errors (a,Errors))
runBuildEnv env action
  = case checked action of
      Build cmp -> cmp env


checked :: Build a -> Build (Either Errors (a,Errors))
checked (Build cmp)
  = Build   (\env0 ->do errsRef <- newIORef errorsNil
                        let env = env0{ envErrors = errsRef }
                        res <- do{ x <- cmp env; return (Right x) }
                               `catch` (\errs -> return (Left errs)) -- ErrorMessage's
                               `catchError` (\err -> makeErr env ErrInternal (show err))  -- error(...)
                               `catchIO` (\exn -> makeErr env ErrBuild (show exn))  -- IO errors
                        errsw <- readIORef errsRef
                        writeIORef errsRef errorsNil
                        case res of
                          Right x    -> return (Right (x,errsw))
                          Left errs  -> return (Left (mergeErrors errsw errs))
            )
  where
    makeErr env errKind msg
      = do let rng = makeSourceRange (show (envModName env)) 1 1 1 1
           return (Left (errorsSingle (errorMessageKind errKind rng (text msg))))

checkedDefault :: a -> Build a -> Build (a,Errors)
checkedDefault def action
  = do res <- checked action
       case res of
         Left errs      -> return (def,errs)
         Right (x,errs) -> return (x,errs)


catchError :: IO a -> (ErrorCall -> IO a) -> IO a
catchError io f
  = io `catch` f


catchIO :: IO a -> (IOException -> IO a) -> IO a
catchIO io f
  = io `catch` f


catchAny :: IO a -> (SomeException -> IO a) -> IO a
catchAny io f
  = io `catch` f

liftIO :: IO a -> Build a
liftIO io = Build (\env -> io)

liftIOError :: IO (Error () a) -> Build a
liftIOError io
  = do res <- liftIO io
       liftError res

liftError :: Error () a -> Build a
liftError res
  = case checkError res of
      Left errs       -> throw errs
      Right (x,warns) -> do addErrors warns
                            return x

-- map concurrently and merge (and rethrow) all errors
mapConcurrent :: (a -> Build b) -> [a] -> Build [b]
mapConcurrent f xs
  = do env <- getEnv
       flags <- getFlags
       ys  <- if (maxConcurrency flags <= 1)
                then liftIO $ mapM (\x -> runBuildEnv env (f x)) xs
                else liftIO $ mapConcurrently (\x -> runBuildEnv env (f x)) xs
       let errs = lefts ys
       if null errs
         then do let (zs,warns) = unzip (rights ys)
                 mapM_ addErrors warns
                 return zs
         else throw (foldr mergeErrors errorsNil errs)

-- pooled is used for I/O operations that need to be limited in total concurrency
pooledIO :: IO a -> Build a
pooledIO io
  = do env <- getEnv
       liftIO $ withSem (envSemPooled env) io

sequentialIO :: Build (IO a -> IO a)
sequentialIO
  = do env <- getEnv
       return (withSem (envSemSequential env))

withSem :: QSem -> IO a -> IO a
withSem sem io
  = do waitQSem sem
       io `finally` signalQSem sem


-- map concurrently and keep errors in the processed module
mapConcurrentModules :: (Module -> Build Module) -> [Module] -> Build [Module]
mapConcurrentModules f modules
  = mapConcurrent (\mod -> withCheckedModule mod (f mod)) modules


instance Functor Build where
  fmap f (Build ie)  = Build (\env -> fmap f (ie env))

instance Applicative Build where
  pure x = seq x (Build (\env -> return x))
  (<*>)  = ap

instance Monad Build where
  -- return = pure
  (Build ie) >>= f
    = Build (\env -> do x <- ie env
                        case (f x) of
                          Build ie' -> ie' env)

instance F.MonadFail Build where
  fail msg = throwError (\penv -> errorMessageKind ErrGeneral rangeNull (text msg))

onBuildException :: Build b -> Build a -> Build a
onBuildException (Build onExn) (Build b)
  = Build (\env -> (b env) `onException` (onExn env))

buildFinally :: Build b -> Build a -> Build a
buildFinally (Build fin) (Build b)
  = Build (\env -> finally (b env) (fin env))

throwError :: (TP.Env -> ErrorMessage) -> Build a
throwError msg
  = do penv <- getPrettyEnv
       liftIO $ throw (errorsSingle (msg penv))

throwErrorKind :: ErrorKind -> (TP.Env -> Doc) -> Build a
throwErrorKind ekind doc
  = do rng <- getCurrentRange
       throwError (\penv -> errorMessageKind ekind rng (doc penv))

getEnv :: Build Env
getEnv
  = Build (\env -> return env)

withEnv :: (Env -> Env) -> Build a -> Build a
withEnv modify (Build action)
  = Build (\env -> action (modify env))

withVFS :: VFS -> Build a -> Build a
withVFS vfs build
  = withEnv (\env -> env{ envVFS = vfsCompose (envVFS env) vfs }) build

lookupVFS :: FilePath -> Build (Maybe (BString,FileTime))
lookupVFS fpath
  = do env <- getEnv
       return (vfsFind (envVFS env) (normalize fpath))

getFlags :: Build Flags
getFlags
  = Build (\env -> return (envFlags env))

getTerminal :: Build Terminal
getTerminal
  = Build (\env -> return (envTerminal env))

getCurrentRange :: Build Range
getCurrentRange
  = do env <- getEnv
       return (makeSourceRange (show (envModName env)) 1 1 1 1)

getColorScheme :: Build ColorScheme
getColorScheme
  = do flags <- getFlags
       return (colorSchemeFromFlags flags)

getPrettyEnv :: Build TP.Env
getPrettyEnv
  = do flags <- getFlags
       env   <- getEnv
       return ((prettyEnvFromFlags flags){ TP.context = envModName env })

hasBuildError :: Build (Maybe Range)
hasBuildError
  = do env  <- getEnv
       errs <- liftIO $ readIORef (envErrors env)
       -- trace ("errors: " ++ show (errors errs)) $ return ()
       case find (\err -> errSeverity err >= SevError) (errors errs) of
         Just err -> return (Just (errRange err))
         _        -> return Nothing

throwOnError :: Build ()
throwOnError
  = do errRng <- hasBuildError
       if isJust errRng then throwNil else return ()

throwNil :: Build ()
throwNil
  = liftIO (throw errorsNil)


addErrors :: Errors -> Build ()
addErrors errs0
  = do env <- getEnv
       liftIO $ modifyIORef' (envErrors env) (\errs1 -> mergeErrors errs0 errs1)

addWarningMessage :: ErrorMessage -> Build ()
addWarningMessage warn
  = addErrors (errorsSingle warn)

addErrorMessage :: ErrorMessage -> Build ()
addErrorMessage err
  = addErrors (errorsSingle err)

addErrorMessages :: [ErrorMessage] -> Build ()
addErrorMessages errs
  = addErrors (Errors errs)

addErrorMessageKind :: ErrorKind -> (TP.Env -> Doc) -> Build ()
addErrorMessageKind ekind doc
  = do rng <- getCurrentRange
       penv <- getPrettyEnv
       addErrorMessage (errorMessageKind ekind rng (doc penv))

phaseTimed :: Int -> String -> (TP.Env -> Doc) -> Build a -> Build a
phaseTimed level p doc action
  = do t0 <- liftIO $ getCurrentTime
       phaseVerbose level p doc
       buildFinally (do t1 <- liftIO $ getCurrentTime
                        phaseVerbose level p (\penv -> text (showTimeDiff t1 t0)))
                    action

phase :: String -> (TP.Env -> Doc) -> Build ()
phase p mkdoc
  = do env <- getEnv
       flags <- getFlags
       if (show (envModName env) `endsWith` "@main" && verbose flags <= 1)
         then return ()
         else phaseVerbose 1 p mkdoc

phaseVerbose :: Int -> String -> (TP.Env -> Doc) -> Build ()
phaseVerbose verboseLevel phase mkDoc 
  = do term <- getTerminal
       flags <- getFlags
       liftIO $ phaseVerboseIO term flags verboseLevel phase mkDoc

{-
phaseVerbose vlevel p doc
  = do flags <- getFlags
       when (verbose flags >= vlevel) $
         phaseShow (verbose flags) p doc

phaseShow :: Int -> String -> (TP.Env -> Doc) -> Build ()
phaseShow v p mkdoc
  = do term    <- getTerminal
       penv    <- getPrettyEnv
       tid     <- liftIO $ myThreadId
       let cscheme = TP.colors penv
           doc = mkdoc penv
           pre = (if isEmptyDoc doc then p else (sfill 8 p ++ ":"))
                 ++ (if v >= 4 then " (thread " ++ showThreadId tid ++ ") " else "")
       liftIO $ termPhase term (color (colorInterpreter cscheme) (text pre) <+> (color (colorSource cscheme) doc))
  where
    showThreadId tid = takeWhile isDigit $ dropWhile (not . isDigit) $ show tid
    sfill n s = s ++ replicate (n - length s) ' '
-}

buildDoesFileExist :: FilePath -> Build Bool
buildDoesFileExist fpath
  = do mb <- lookupVFS fpath
       case mb of
        Just _ -> return True
        _      -> liftIO $ doesFileExist fpath

buildDoesFileExistAndNotEmpty :: FilePath -> Build Bool
buildDoesFileExistAndNotEmpty fpath
  = do mb <- lookupVFS fpath
       case mb of
         Just (content,_) -> return $! not (bstringIsEmpty content)
         _                -> liftIO $ doesFileExistAndNotEmpty fpath

getFileTime :: FilePath -> Build FileTime
getFileTime "" = return fileTime0
getFileTime fpath
  = do mb <- lookupVFS fpath
       case mb of
         Just (_, t) -> return t
         Nothing     -> liftIO $ F.getFileTime fpath

maybeGetFileTime :: FilePath -> Build (Maybe FileTime)
maybeGetFileTime fpath
  = do ft <- getFileTime fpath
       return (if ft == fileTime0 then Nothing else Just ft)

getFileContents :: HasCallStack => FilePath -> Build BString
getFileContents fpath
  = do mb <- lookupVFS fpath
       case mb of
         Just (content, _) -> return content
         Nothing           -> liftIO $ readInput fpath


-- attribute exceptions to a certain module
withModuleName :: ModuleName -> Build a -> Build a
withModuleName mname action
  = withEnv (\env -> env{ envModName = mname }) action

-- catch all errors and keep to them to the module
withCheckedModule :: Module -> Build Module -> Build Module
withCheckedModule mod action
  = withModuleName (modName mod) $
    do res <- checked action
       case res of
         Left errs          -> return mod{ modErrors = mergeErrors errs (modErrors mod) }
         Right (mod',warns) -> return mod'{ modErrors = mergeErrors warns (modErrors mod') }


{---------------------------------------------------------------
  Expand [INCLUDE=file:snippet] in the code blocks of literate documents.
  Only inside a code block (between ``` lines): elsewhere the line is a
  Madoko include, which Madoko expands after the compiler -- book.kk.md
  assembles its chapters that way, and each chapter is compiled on its own.
  An included file is code, so includes in it are expanded too.
---------------------------------------------------------------}

expandIncludes :: FilePath -> [FilePath] -> Bool -> BString -> Build BString
expandIncludes currentPath stack inCode input
  = do lines <- expandLines inCode (BC.lines input)
       return (B.intercalate (BC.singleton '\n') lines)
  where
    expandLines _ [] = return []
    expandLines code (line:rest)
      = do let isFence = "```" `isPrefixOf` trim (BC.unpack line)
           line' <- if code && not isFence then expandLine currentPath stack line else return line
           rest' <- expandLines (if isFence then not code else code) rest
           return (line' : rest')

expandLine :: FilePath -> [FilePath] -> BString -> Build BString
expandLine currentPath stack line
  = let s = trim (BC.unpack line) in
    if "[INCLUDE=" `isPrefixOf` s && "]" `isSuffixOf` s
      then let content = take (length s - 10) (drop 9 s) -- remove [INCLUDE= and ]
               (fname, snippet) = case break (==':') content of
                                    (f, ':':snip) -> (f, snip)
                                    (f, _)        -> (f, "")
               dir = dirname currentPath
               relPath = joinPath dir fname
           in do mbPath <- searchInclude relPath fname
                 case mbPath of
                   Nothing -> do addWarningMessage (warningMessageKind ErrBuild rangeNull (text ("include not found: " ++ fname)))
                                 return line
                   Just includePath ->
                     if includePath `elem` stack
                       then throwError (\_ -> errorMessageKind ErrBuild rangeNull (text ("recursive include: " ++ includePath)))
                       else do content <- getFileContents includePath
                               rawSnippet <- extractSnippet snippet content
                               expandIncludes includePath (includePath:stack) True rawSnippet
      else return line

searchInclude :: FilePath -> FilePath -> Build (Maybe FilePath)
searchInclude relPath fname
  = do exist <- buildDoesFileExist relPath
       if exist then return (Just relPath)
         else do mb <- searchSourceFile "" fname
                 case mb of
                   Just (root,stem) -> return (Just (joinPath root stem))
                   _ -> return Nothing

extractSnippet :: String -> BString -> Build BString
extractSnippet "" content = return content
extractSnippet name content
  = do let ls = BC.lines content
           startTag = "// begin " ++ name
           endTag   = "// end " ++ name
           isTag tag l = trim (BC.unpack l) == tag
           (pre, post) = span (not . isTag startTag) ls
       case post of
         (_:rest) -> let (snippet, _) = span (not . isTag endTag) rest
                     in return (B.intercalate (BC.singleton '\n') snippet)
         [] -> do addWarningMessage (warningMessageKind ErrBuild rangeNull (text ("snippet not found: " ++ name)))
                  return BC.empty
