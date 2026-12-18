------------------------------------------------------------------------------
-- Copyright 2012-2021, Microsoft Research, Daan Leijen.
--
-- This is free software; you can redistribute it and/or modify it under the
-- terms of the Apache License, Version 2.0. A copy of the License can be
-- found in the LICENSE file at the root of this distribution.
-----------------------------------------------------------------------------
{-
    Parse concrete syntax.
-}
-----------------------------------------------------------------------------
module Syntax.Parse( parseProgramFromFile, parseProgramFromString
                   , parseValueDef
                   , parseTypeDef
                   , parseExpression
                   , parseType

                   , parseDependencies
                   , parseProgramFromLexemes

                   -- used by the core parser
                   , lexParse, parseLex, LexParser, parseLexemes, parseInline, ignoreSyntaxWarnings
                   , PState(..)
                   , targetGuard, getTargetPlatform, firstof

                   , visibility, modulepath, importAlias, {- parseFip, -} parseTailFip
                   , tbinderId, funid, paramid
                   , braced, semiBraces, semis, semiColons1, semiBraced
                   , angles, anglesCommas, parensCommas, parens, curlies
                   , semiColon, lparen, rparen, langle, rangle, comma, lapp, lidx, bar
                   , qtypeid, qvarid, qconid, qidop, identifier, qoperator, varid, idop, op
                   , integer, charLit, floatLit, stringLit
                   , special, specialId, specialOp, specialConId, wildcard
                   , keyword, dockeyword, docconid
                   , typeDeclKind
                   , paramInfo
                   , pwarningMessage
                   ) where

import Lib.Trace
import Data.Char (toLower)
import Data.List (intersperse,unzip4,sortBy,isPrefixOf)
import Data.Maybe (isJust,isNothing,catMaybes)
import Data.Either (partitionEithers)
import Lib.PPrint hiding (string,parens,integer,semiBraces,lparen,comma,angles,rparen,rangle,langle)
import qualified Lib.PPrint as PP (string)

import Control.Monad (mzero,when)
import Data.Monoid (Endo(..))
import Text.Parsec hiding (space,tab,lower,upper,alphaNum,sourceName,optional)
import Text.Parsec.Error
import Text.Parsec.Pos           (newPos)

import Common.Error as Err
import Common.Name
import Common.NamePrim
import Common.Range hiding (after)
import Common.File
import Platform.Config
import Platform.Runtime( unsafePerformIO, exCatch )
import Common.Error
import Common.Failure (failure, HasCallStack)
import Common.Syntax
import Common.ResumeKind

import Syntax.Syntax
import Syntax.Lexeme
import Syntax.Lexer   ( lexing )
import Syntax.Layout  ( layout, lexSource )
import Syntax.Promote ( promote, promoteType, quantify, promoteFree )
import Common.ColorScheme (defaultColorScheme)
import Syntax.Pretty (ppSyntaxDef, ppSyntaxExpr)
import Type.Pretty (defaultEnv)
import qualified Control.Monad.State as Mon


-----------------------------------------------------------
-- Parser on token stream
-----------------------------------------------------------

type PWarnings = [(String, Range)]
data PState = PState{ pwarnings :: PWarnings, ptargetPlatform :: TargetPlatform
                    , puniqueId :: !Int  -- ^ type-variable id supply for core interfaces
                    }

type LexParser a  = Parsec [Lexeme] PState a

parseLex :: Lex -> LexParser Lexeme
parseLex lex
  = token showTok posFromTok testTok
  where
    showTok (Lexeme _ lex)       = show lex
    posFromTok (Lexeme range _)  = newPos "" (posLine (rangeStart range)) (posColumn (rangeStart range))
    testTok l@(Lexeme _ lex')    | sameLex lex lex'  = Just l
                                 | otherwise         = Nothing


optional p  = do { p; return True } <|> return False

-----------------------------------------------------------
-- Parse varieties
-----------------------------------------------------------
parseProgramFromFile :: HasCallStack => Bool -> Bool -> TargetPlatform -> FilePath -> IO (Error a UserProgram)
parseProgramFromFile allowAt semiInsert tpl fname
  = do input <- readInput fname
       return (parseProgramFromString allowAt semiInsert input tpl fname)
{-
       case checkError result of
          Right (a, warnings) -> do logSyntaxWarnings warnings
                                    return result
          Left err  -> return result

logSyntaxWarnings :: [(Range, Doc)] -> IO ()
logSyntaxWarnings warnings
  = putPretty (prettyWarnings "" True defaultColorScheme warnings)
-}

parseProgramFromString :: Bool -> Bool -> BString -> TargetPlatform -> FilePath -> Error a UserProgram
parseProgramFromString allowAt semiInsert input tpl fname
  = do ((prog,lexemes), syntaxWarnings) <- lexParse allowAt semiInsert id program tpl fname 1 input
       addWarnings (map (\(s, r) -> warningMessageKind ErrParse r (text s)) syntaxWarnings) $
        return prog

parseValueDef :: Bool -> FilePath -> Int -> String -> Error () UserDef
parseValueDef semiInsert sourceName line input
  = lexParseS semiInsert (const valueDefinition) targetPlatformDefault  sourceName line input

parseTypeDef :: Bool -> FilePath -> Int -> String -> Error () (UserTypeDef,[UserDef])
parseTypeDef semiInsert sourceName line input
  = lexParseS semiInsert (const typeDefinition) targetPlatformDefault  sourceName line input

parseType :: Bool -> FilePath -> Int -> Name -> String -> Error () UserTypeDef
parseType semiInsert sourceName line name input
  = lexParseS semiInsert (const (userType name)) targetPlatformDefault sourceName line input

parseExpression :: Bool -> FilePath -> Int -> Name -> String -> Error () UserDef
parseExpression semiInsert sourceName line name input
  = lexParseS semiInsert (const (expression name)) targetPlatformDefault sourceName line input

ignoreSyntaxWarnings :: Error b (a, [(String, Range)]) -> Error b a
ignoreSyntaxWarnings result =
  do (x, syntaxWarnings) <- result
     return x

lexParseS :: Bool -> (Source -> LexParser b) -> TargetPlatform -> FilePath -> Int -> String -> Error a b
lexParseS semiInsert p tpl sourceName line str
  = do
      ((result,lexemes), syntaxWarnings) <- (lexParse False semiInsert id p tpl sourceName line (stringToBString str))
      return $ trace (concat (intersperse "\n" (map fst syntaxWarnings))) $ result

runStateParser :: LexParser a -> TargetPlatform -> SourceName -> [Lexeme] -> Either ParseError (a, PWarnings)
runStateParser p tpl sourceName lex =
  runParser (pp p) (PState [] tpl 0) sourceName lex
  where
    pp :: LexParser a -> LexParser (a,PWarnings)
    pp p =
      do r <- p
         s <- getState
         return (r, pwarnings s)

lexParse :: Bool -> Bool -> ([Lexeme]-> [Lexeme]) -> (Source -> LexParser a) -> TargetPlatform -> FilePath -> Int -> BString -> Error b ((a,[Lexeme]), [(String, Range)])
lexParse allowAt semiInsert preprocess p tpl sourceName line rawinput
  = let source = Source sourceName rawinput
        lexemes = lexSource allowAt semiInsert preprocess line source
    in  -- trace  (unlines (map show lexemes)) $
        case (runStateParser (p source) tpl sourceName lexemes) of
          Left err     -> makeParseError (errorRangeLexeme lexemes {-used to be raw lexemes-} source) err
          Right (x,s)  -> return ((x,lexemes),s)


parseProgramFromLexemes :: TargetPlatform -> Source -> [Lexeme] -> Error () UserProgram
parseProgramFromLexemes tpl source lexemes
  = do (prog, syntaxWarnings) <- parseLexemes (program source) tpl source lexemes
       addWarnings (map (\(s, r) -> warningMessageKind ErrParse r (text s)) syntaxWarnings) $
         return prog


parseDependencies :: TargetPlatform -> Source -> [Lexeme] -> Error () (Name,Range,[Import])
parseDependencies tpl source lexemes
  = case (runStateParser (pmoduleDeps source) tpl (sourceName source) lexemes) of
      Left err         -> -- trace "failed to parse imports" $
                          makeParseError (errorRangeLexeme lexemes source) err
      Right (x,warns)  -> -- addWarnings (map (\(s, r) -> warningMessageKind ErrParse r (text s)) warns) $
                          -- trace ("dependencies: " ++ show x) $
                          return x

parseLexemes :: LexParser a -> TargetPlatform -> Source -> [Lexeme] -> Error () (a, [(String, Range)])
parseLexemes p tpl source@(Source sourceName _) lexemes
  = case (runStateParser p tpl sourceName lexemes) of
      Left err -> makeParseError (errorRangeLexeme lexemes source) err
      Right x  -> return x


makeParseError :: (ParseError -> Range) -> ParseError -> Error b a
makeParseError toRange perr
  = errorMsg (errorMessageKind ErrParse (toRange perr) errorDoc)
  where
    errorDoc
      = PP.string ("invalid syntax" ++ (drop 1 $ dropWhile (/=':') $ show perr))


errorRangeLexeme :: [Lexeme] -> Source -> ParseError -> Range
errorRangeLexeme lexemes source perr
  = case dropWhile (\r -> r < range) (map getRange lexemes) of
      (lrange : _) | rangeStart lrange == rangeStart range  -> lrange
      _            -> range
  where
    range = makeRange pos pos
    pos = makePos source (-1) (sourceLine (errorPos perr)) (sourceColumn (errorPos perr))


{--------------------------------------------------------------------------
  Interactive
--------------------------------------------------------------------------}
interactive :: LexParser a -> LexParser a
interactive p
  = do x <- p
       many semiColon
       eof
       return x

valueDefinition :: LexParser UserDef
valueDefinition
  = interactive (pureDecl Private)


typeDefinition :: LexParser (UserTypeDef,[UserDef])
typeDefinition
  = interactive (do tdef <- aliasDecl Public
                    return (tdef,[])
                 <|>
                 typeDecl Public)

expression :: Name -> LexParser (UserDef) -- ,UserDef)
expression name
  = interactive $
    do e <- aexpr
       let r = getRange e
       return (Def (ValueBinder (unqualify name) () (Lam [] e False r) r r)  r Public (DefFun [] noFip) InlineNever ""
              )

userType :: Name -> LexParser UserTypeDef
userType name
  = interactive $
    do tp <- ptype
       let rng = getRange tp
       return (Synonym (TypeBinder name KindNone rangeNull rangeNull) [] tp rng Public "")


-----------------------------------------------------------
-- Program
-----------------------------------------------------------
program :: Source -> LexParser UserProgram
program source
  = do many semiColon
       p <- pmodule source
       eof
       return p

pmodule :: Source -> LexParser UserProgram
pmodule source
  = do (vis,doc,name,nameRng) <- pmoduleDecl (sourceName source)
       programBody vis source name nameRng doc

pmoduleDecl :: FilePath -> LexParser (Visibility,String,ModuleName,Range)
pmoduleDecl fpath
  = do (_,doc) <- dockeyword "module"
       (name,rng) <- modulepath
       return (Private,doc,name,rng)
  <|>
    let mname = pathToModuleName (noexts (basename fpath))
    in seq mname $ return (Public, "", mname, rangeNull)


-----------------------------------------------------------
-- Lex imports only; this is more lenient
-----------------------------------------------------------

pmoduleDeps :: Source -> LexParser (Name,Range,[Import])
pmoduleDeps source
  = do many semiColon
       (vis,doc,modname,nameRng) <- pmoduleDecl (sourceName source)
       imports <- pimportDecls
       return (modname,nameRng,includeStdCore modname imports)
       -- no eof.. try to parse as far as possible

pimportDecls :: LexParser [Import]
pimportDecls
  = -- no braced as we only scan the start
    do many semiColon
       optional (do { lcurly; return () } <|> do { parseLex LexInsLCurly; return () })
       many semiColon
       catMaybes <$> semis0 importDecl

semis0 :: LexParser a -> LexParser [a]
semis0 p
  = sepEndBy p (many semiColon)  -- lenient: allow semiColon separator or not



-----------------------------------------------------------
-- Program body
-----------------------------------------------------------
programBody :: Visibility -> Source -> Name -> Range -> String -> LexParser UserProgram
programBody vis source modName nameRange doc
  = do many semiColon
       (imports, fixDefss, topDefss)
          <- braced (do mbimps <- semis importDecl
                        fixs  <- semis fixDecl
                        tdefs <- semis (topdef vis)
                        return (catMaybes mbimps,fixs,tdefs))
       many semiColon
       let (defs,typeDefs,externals) = splitTopDefs (concat topDefss)
       return (Program source modName nameRange [TypeDefRec typeDefs] [DefRec defs]
                 (includeStdCore modName imports) externals (concat fixDefss) doc)

includeStdCore :: Name -> [Import] -> [Import]
includeStdCore modname imports
  = if (isSystemCoreName modname || any (\imp -> importName imp == nameSystemCore) imports)
      then imports
      else [Import nameSystemCore nameSystemCore rangeNull rangeNull rangeNull Private False] ++ imports

braced p
  = do lcurly
       many semiColon
       x <- p
       many semiColon
       rcurly
       return x
  <|>
    do parseLex LexInsLCurly
       many semiColon
       x <- p
       many semiColon
       parseLex LexInsRCurly
       return x
  <|>
    p

-- collect definitions
data TopDef
  = DefValue   UserDef
  | DefType    UserTypeDef
  | DefExtern  External

splitTopDefs ds
  = fold ([],[],[]) ds
  where
    fold (defs,tdefs,edefs) []  = (reverse defs, reverse tdefs, reverse edefs)
    fold (defs,tdefs,edefs) (d:ds)
      = case d of
          DefValue def  -> fold (def:defs,  tdefs, edefs) ds
          DefType tdef  -> fold (defs, tdef:tdefs, edefs) ds
          DefExtern edef-> fold (defs, tdefs, edef:edefs) ds


topdef :: Visibility -> LexParser [TopDef]
topdef vis
  = do def <- pureDecl vis
       return [DefValue def]
  <|>
    do tdef <- aliasDecl vis
       return [DefType tdef]
  <|>
    do (tdef,cdefs) <- typeDecl vis
       return ([DefType tdef] ++ map DefValue cdefs)
  <|>
    do effectDecl vis
  <|>
    do externDecl vis

{---------------------------------------------------------------
  Import declaration
---------------------------------------------------------------}
importDecl :: LexParser (Maybe Import)
importDecl
  = do (vis,vrng,rng0,open) <- try $ do (vis,vrng) <- visibility Private
                                        isOpen <- do { specialId "@open"; return True } <|> return False
                                        rng0  <- keyword "import"
                                        return (vis,vrng,rng0,isOpen)
       mbalias <- importAlias
       return (fmap (\(asname,name,asrng,namerng) -> Import asname name asrng namerng (combineRanges [vrng,rng0,namerng]) vis open) mbalias)

importAlias :: LexParser (Maybe (Name,Name,Range,Range))
importAlias
  = do (name1,rng1) <- modulepath
       (do keyword "="
           (name2,rng2) <- modulepath
           return (Just (name1,name2,rng1,rng2))
        <|> 
        do mbentry <- firstof <$> semiBraces importConditional
           case mbentry of
             Nothing -> do pwarningMessage ("unsupported target in conditional import " ++ show name1) rng1
                           return Nothing
             Just (name2,rng2) -> return (Just (name1,name2,rng1,rng2))
        <|> return (Just (name1,name1,rng1,rng1)) )

importConditional :: LexParser (Maybe (Name,Range))
importConditional 
  = do matches <- targetGuard
       namerng <- modulepath
       return $! if matches then Just namerng else Nothing

visibility :: Visibility -> LexParser (Visibility,Range)
visibility vis
  =   do rng <- keywordOr "pub" ["public"]
         return (Public,rng)
  <|> do rng <- keyword "private"
         pwarningMessage "using 'private' is deprecated, only use 'pub' to make declarations public" rng
         return (Private,rng)
  <|> return (vis,rangeNull)


parseInline :: LexParser DefInline
parseInline
  =   do { specialId "inline"; return InlineAlways }
  <|> do { specialId "noinline"; return InlineNever }
  <|> return InlineAuto

{--------------------------------------------------------------------------
  External
--------------------------------------------------------------------------}
externDecl :: Visibility -> LexParser [TopDef]
externDecl dvis
  = do lr <- try ( do (krng,_) <- dockeyword "extern"
                      keyword "import"
                      return (Left (externalImport krng)))
            <|>
             try ( do (krng,_) <- dockeyword "extern"
                      specialId "include"
                      warnDeprecated "include" "import" krng
                      return (Left (externalImport krng)))
            <|>
             try ( do (vis,vrng) <- visibility dvis
                      inline     <- parseInline
                      (fip,frng) <- parseTailFip
                      (krng,doc) <- dockeyword "extern"
                      return (Right (combineRanges [vrng,frng,krng], vis, doc, inline, fip)))
       case lr of
         Left p -> do mbextern <- p
                      case mbextern of 
                        Nothing     -> return []
                        Just extern -> return [DefExtern extern]
         Right (krng,vis,doc,inline,fip)
           -> do (name,nameRng) <- funid {-toplevel-}
                 (pars,pinfos,args,tp,annotate)
                   <- do keyword ":"
                         tp <- ptype  -- no "some" allowed
                         (pars,args) <- genParArgs (promoteType tp)
                         return (pars,[]{-all owned-},args,tp,\body -> Ann body tp (getRange tp))
                      <|>
                      do tpars <- typeparams
                         (pars, pinfos, parRng) <- declParams True {-allowBorrow-} (inline /= InlineAlways) -- allow defaults?
                         (teff,tres)   <- annotResult
                         let tp = typeFromPars nameRng pars teff tres
                             lift :: ValueBinder UserType (Maybe UserExpr) -> ValueBinder (Maybe UserType) (Maybe UserExpr)
                             lift (ValueBinder name tp expr rng1 rng2) = ValueBinder name (Just tp) expr rng1 rng2
                         genParArgs tp -- checks the type
                         return (map lift pars,pinfos,genArgs pars,tp,\body -> promote [] tpars [] (Just (Just teff, tres)) body)
                 mbBody <- externalBody
                 (expr,rng) <- case mbBody of
                                  Nothing -> do pwarningMessage ("unsupported external: " ++ show name) nameRng
                                                tpl <- getTargetPlatform
                                                let fname = show (show name)
                                                    expr = ExternalInline $ case tplTarget tpl of 
                                                             JS _ -> "$std_core_types.kk_unsupported_external(" ++ fname ++ ")"
                                                             CS   -> "Primitive.UnsupportedExternal(" ++ fname ++ ")"
                                                             C _  -> "kk_unsupported_external(" ++ fname ++ ")"
                                                             _    -> "kk_unsupported_external(" ++ fname ++ ")"
                                                return (expr,nameRng)
                                  Just res -> return res
                 if (inline == InlineAlways)
                  then return [DefExtern (External name tp pinfos nameRng (combineRanges [krng,rng]) expr vis fip doc)]
                  else do let externName = newHiddenExternalName name
                              fullRng    = combineRanges [krng,rng]
                              extern     = External externName tp pinfos (before nameRng) (before fullRng) expr Private fip doc
                              body       = annotate (Lam pars (App (Var externName False rangeNull) args fullRng) True fullRng)
                              binder     = ValueBinder name () body nameRng fullRng
                              extfun     = Def binder fullRng vis (defFunEx pinfos fip) InlineNever doc
                          return [DefExtern extern, DefValue extfun]
  where
    typeFromPars :: Range -> [ValueBinder UserType (Maybe UserExpr)] -> UserType -> UserType -> UserType
    typeFromPars rng pars teff tres
      = promoteType $ TpFun [(binderName p, binderType p) | p <- pars] teff tres rng

    genArgs pars
      = [(Nothing,Var (binderName p) False (before (getRange p))) | p <- pars]

    genParArgs tp
      = case tp of
          TpQuan QSome _ _ _ -> fail "external types cannot contain unspecified ('_') types"
          TpQuan QExists _ _ _ -> fail "external types cannot contain existential types"
          TpQuan _ _ t _ -> genParArgs t
          TpParens t _   -> genParArgs t
          TpAnn t _      -> genParArgs t
          TpFun pars _ _ _ -> return $ genFunParArgs pars
          _                -> fail "external declarations must have a function type"

    genFunParArgs pars
      = unzip (map genParArg (zip pars [1..]))

    genParArg ((name,tp),idx)
      = let fullName = if name == nameNil then newHiddenNameEx "arg" (show idx) else name
            rng = rangeNull -- before (getRange tp)
        in (ValueBinder fullName Nothing Nothing rng rng
           ,(Nothing,Var fullName False rng))

firstof :: [Maybe a] -> Maybe a
firstof mbs
  = case dropWhile isNothing mbs of
      (just:_) -> just
      _        -> Nothing


externalImport :: Range -> LexParser (Maybe External)
externalImport rng1
  = do keyword "="
       mbentry <- externalImportEntry
       return (fmap (\entry -> ExternalImport entry rng1) mbentry)
  <|>
    do (mbentries,rng2) <- semiBracesRanged externalImportEntry
       return (fmap (\entry -> ExternalImport entry (combineRange rng1 rng2)) (firstof mbentries))
  where
    externalImportEntry :: LexParser (Maybe [(String,String)])
    externalImportEntry
      = do matches <- targetGuard
           (keyvals,rng) <- do key <- externalImportKey
                               (val,rng)   <- stringLit
                               return ([(key,val)],rng)
                            <|> semiBracesRanged externalImportKeyVal
           if matches
            then do tpl <- getTargetPlatform 
                    keyvalss <- mapM (externalIncludes (tplTarget tpl) rng) keyvals
                    return (Just (concat keyvalss))
            else return Nothing

    externalImportKeyVal
      = do key <- externalImportKey
           keyword "="
           (val,_) <- stringLit
           return (key,val)

    externalImportKey
      = do (id,_) <- varid
           return (show id)

    externalIncludes target rng (key,fname)  | key == "file" || key == "header-file" || key == "header-end-file"
     = if (isTargetC target && null (extname fname) && key=="file")
         then do incH <- include "header-include-inline" (fname ++ ".h")
                 incC <- include "include-inline" (fname ++ ".c")
                 return (incH ++ incC)
       else if (isTargetC target && key=="header-file")
         then include "header-include-inline" fname
       else if (isTargetC target && key=="header-end-file")
         then include "header-end-include-inline" fname
       else if (key == "file")
         then include "include-inline" fname
         else return [(key,joinPath (dirname currentFile) fname)]
     where
       currentFile = Common.Range.sourceName (rangeSource rng)
       -- the include path is relative to the source file and is kept for dependency checks in the build
       include ikey path
         = do content <- preadFile (joinPath (dirname currentFile) path)
              return [(ikey,content),("include-path",path)]
    externalIncludes target rng (key,val)
      = return [(key,val)]

    preadFile :: FilePath -> LexParser String
    preadFile fpath
      = do mbContent <- ptryReadFile fpath
           case mbContent of
             Just content -> return content
             Nothing      -> fail ("unable to read external file: " ++ fpath)

    ptryReadFile :: FilePath -> LexParser (Maybe String)
    ptryReadFile fpath
      = do pos <- getPosition
           let mbContent  = unsafePerformIO $ exCatch (do -- putStrLn ("reading: " ++ fpath);
                                                          content <- readTextFile fpath
                                                          case content of
                                                            Just c  -> seqString c $ return (Just c)
                                                            Nothing -> return Nothing
                                                      ) (\exn -> return Nothing)
           case mbContent of
             Just content -> return (Just content)
             Nothing      -> return Nothing


externalBody :: LexParser (Maybe (ExternalCall,Range))
externalBody
  = firstof <$> semiBraces externalEntry

externalEntry :: LexParser (Maybe (ExternalCall,Range))
externalEntry
  = do matches    <- targetGuard
       (call,rng) <- externalCall
       return $ if matches then Just (call,rng) else Nothing

externalCall
  = do f <- do specialId "inline"
               return ExternalInline
            <|>
            do return ExternalCall
       (s,rng) <- stringLit
       return (f s,rng)


targetGuard:: LexParser Bool
targetGuard
  = do backend <- externalBackend
       attrs   <- externalAttrs
       tpl     <- getTargetPlatform
       matches <- mapM (matchAttrs tpl) (backend ++ attrs)
       return $! (and matches)
  where
    externalAttrs :: LexParser [(String,[(String,Range)],Range)]
    externalAttrs 
      = do special "[" <?> ""
           attrs <- sepEndBy externalAttr comma
           special "]"
           return attrs
      <|>
        return []

    externalAttr
      = do (attr,rng) <- strid
           keyword "="
           vals  <- strid `sepBy1` bar
           return (attr,vals,rng)
      where
        strid = do{ (id,rng) <- varid; return (show id,rng) } <|> stringLit

    externalBackend :: LexParser [(String,[(String,Range)],Range)]
    externalBackend
      = do (val,rng) <- choice (map (\s -> do{ rng <- specialId s; return (s,rng) }) ["c","js","cs","default"])
           return [("backend",[(val,rng)],rng)]
      <|>
        return []

    matchAttrs :: TargetPlatform -> (String,[(String,Range)],Range) -> LexParser Bool
    matchAttrs tpl (attr,vals,rng)
      = do matches <- mapM (\val -> matchAttr tpl attr val rng) vals
           return (or matches)  -- vals is OR of potential matches
           
    matchAttr :: TargetPlatform -> String -> (String,Range) -> Range -> LexParser Bool    
    matchAttr tpl attr (val,valrng) rng
      = case attr of 
          "os"      -> return $ matchOS val (tplOS tpl)
          "arch"    -> return $ matchArch val (tplArch tpl)
          "host"    -> case targetFromHost val of
                         Just tgt -> return $ matchTarget tgt (tplTarget tpl)
                         Nothing  -> do pwarningMessage ("unknown host: " ++ show val) valrng
                                        return False
          "backend" -> case targetFromBackend val of
                         Just tgt  -> return $ matchTarget tgt (tplTarget tpl)
                         Nothing   -> do pwarningMessage ("unknown backend: " ++ show val) valrng
                                         return False                                        
          "target"  -> case targetPlatformFromString val of
                         Just tpl' -> return $ matchTargetPlatform tpl' tpl
                         Nothing   -> do pwarningMessage ("unknown target: " ++ show val) valrng
                                         return False                                        
          "platform"-> case platformFromString val of
                         Just pl  -> return $ matchPlatform pl (tplPlatform tpl)
                         Nothing  -> do pwarningMessage ("unknown platform: " ++ show val) valrng
                                        return False
          "buildcfg"-> let defs = map trim (splitOn (\c->c==',') val)
                       in return $ matchBuildDefs defs (tplBuildDefs tpl)
          _ -> do pwarningMessage ("unknown attribute for target: " ++ show attr) rng
                  return True

    


{--------------------------------------------------------------------------
  Fixity declaration
--------------------------------------------------------------------------}
fixDecl :: LexParser FixDefs
fixDecl
  = do (vis,vrng,assoc) <- try $ do (vis,vrng) <- visibility Private
                                    assoc <- assocDef
                                    return (vis,vrng,assoc)
       (n,_) <- integer
       -- convenient to check here, but it really should be done during static analysis.
       if (n < 0 || n > 100)
        then fail "The precedence must be between 0 and 100"
        else return ()
       let prec = fromInteger n
       names <- sepBy1 identifier comma
       return [FixDef name (FixInfix prec assoc) (combineRange vrng rng) vis | (name,rng) <- names]
{-
  <|>
    do fix   <- do{ keyword "prefix"; return FixPrefix }
                <|>
                do{ keyword "postfix"; return FixPostfix }
       names <- sepBy1 identifier comma
       return [FixDef name fix rng | (name,rng) <- names]
-}
assocDef
  =   do keyword "infixl"; return AssocLeft
  <|> do keyword "infixr"; return AssocRight
  <|> do keyword "infix"; return AssocNone

{--------------------------------------------------------------------------
  Type definitions
--------------------------------------------------------------------------}
aliasDecl :: Visibility -> LexParser UserTypeDef
aliasDecl dvis
  = do (vis,vrng,trng,doc) <- try$ do (vis,vrng) <- visibility dvis
                                      (trng,doc) <- dockeyword "alias"
                                      return (vis,vrng,trng,doc)
       tbind <- tbinderDef
       (tpars,kind,krng) <- typeKindParams
       keyword "="
       tp <- ptype
       let range = combineRanges [vrng,trng,krng,getRange tp]
       return (Synonym (tbind kind) tpars tp range vis doc)

typeDecl,dataTypeDecl,structDecl :: Visibility -> LexParser (UserTypeDef, [UserDef])
typeDecl dvis
  = dataTypeDecl dvis <|> structDecl dvis

dataTypeDecl dvis =
   do (vis,defvis,vrng,(typeSort,trng,doc,ddef)) <-
          (try $
            do rng <- keyword "abstract"
               x   <- typeDeclKind
               return (Public,Private,rng,x)
            <|>
            do (vis,vrng) <- visibility dvis
               x <- typeDeclKind
               return (vis,vis,vrng,x))
      tbind <- if dataDefIsExtend ddef
                then do (qid,rng) <- qtypeid
                        return (\kind -> TypeBinder qid kind rng (combineRanges [vrng,trng,rng]))
                else tbinderDef
      (tpars,kind,prng) <- typeKindParams
      let name = tbind kind
          resTp = TpApp (tpCon name) (map tpVar tpars) (combineRanged name tpars)
      (cs,crng)    <- semiBracesRanged (constructor defvis tpars resTp) <|> return ([],rangeNull)
      let (constrs,creatorss) = unzip cs
          range   = combineRanges [vrng,trng, getRange (tbind kind),prng,crng]
      return (DataType name tpars constrs range vis typeSort ddef DataNoEffect doc, concat creatorss)
   where
    tpVar tb = TpVar (tbinderName tb) (tbinderRange tb)
    tpCon tb = TpCon (tbinderName tb) (tbinderRange tb)


structDecl dvis =
   do (vis,defvis,ddef,vrng,trng,doc) <-
        (try $
          do (vis,dvis,rng1) <-    do { rng <- keyword "abstract"; return (Public,Private,rng) }
                               <|> do { (vis,rng) <- visibility dvis; return (vis,vis,rng) }
             (rng2,ddef)     <-    do { rng <- specialId "value"; return (rng, DataDefValue valueReprZero) }
                               <|> do { rng <- specialIdOr "reference" ["ref"];
                                        -- pwarningMessage "using 'reference' is deprecated and is always the default now";
                                        return (rng,DataDefNormal) }
                               <|> do { return (rng1,DataDefAuto True) }
             (trng,doc) <- dockeyword "struct"
             return (vis,dvis,ddef,combineRanges [rng1,rng2,trng], trng, doc))

      tbind <- tbinderDef
      tpars <- angles tbinders <|> return []
      let name = tbind KindNone
          resTp = TpApp (tpCon name) (map tpVar tpars) (combineRanged name tpars)

      (pars,prng)  <- conPars defvis
      let (tid,rng) = getRName name
          conId     = toConstructorName tid
          (usercon,creators) = makeUserCon conId tpars resTp [] pars Nothing rng (combineRange rng prng) defvis doc
      return (DataType name tpars [usercon] (combineRanges [vrng,trng,rng,prng]) vis Inductive ddef DataNoEffect doc, creators)

tpVar tb = TpVar (tbinderName tb) (tbinderRange tb)
tpCon tb = TpCon (tbinderName tb) (tbinderRange tb)

  {-
  <|>
    do trng <- keyword "enum"
       tbind <- tbinderDef
       es <- semiBraces enum <|> return []
       return (DataType (tbind KindNone) [] es (combineRanged trng es))

enum
  = do (con,rng) <- constructorId
       return (UserCon con [] [] rng rng)
  -}

typeDeclKind :: LexParser (DataKind,Range,String,DataDef)
typeDeclKind
  = try (
    do (rng1,kind) <-     do { rng <- specialIdOr "div" ["rec"]; return (rng,Retractive) }
                      <|> do { rng <- specialId "co"; return (rng,CoInductive) }
       (rng2,doc)  <- dockeyword "type"
       return (kind,combineRanges [rng1,rng2],doc,DataDefNormal)
    )
  <|>
    try (
    do (rng1, ddef)          <- do { rng <- specialId "open"; return (rng, DataDefOpen False) }
                            <|> do { rng <- specialId "extend"; return (rng, DataDefOpen True) }
                            <|> do { rng <- specialId "value"; return (rng, DataDefValue valueReprZero) }
                            <|> do { rng <- specialId "lazy"; (fip,frng) <- parseTailFip; return (combineRange rng frng, DataDefLazy fip) }
                            <|> do { rng <- specialIdOr "reference" ["ref","heap"];
                                    return (rng, DataDefNormal) }
                            <|> return (rangeNull, DataDefAuto False {-not a struct-})
       (rng2,doc) <- dockeyword "type"
       return (Inductive,combineRanges [rng1,rng2],doc,ddef))


typeKindParams
   = do (tpars,rng) <- anglesRanged tbinders
        kind  <- kindAnnot
        return (tpars,kind,combineRanged rng kind)
     <|>
     do kind <- kindAnnot
        return ([],kind,getRange kind)
     <|>
        return ([],KindNone,rangeNull)


constructor :: Visibility -> [UserTypeBinder] -> UserType -> LexParser (UserCon UserType UserType UserKind, [UserDef])
constructor defvis foralls resTp
  = do ((vis,vrng),(rng0,doc),(con,rng),(mbLazyFip,lrng)) <- try $ do v <- visibility defvis
                                                                      mbLazyFip <- do specialId "lazy"
                                                                                      (fip,rng) <- parseTailFip
                                                                                      return (Just fip,rng)
                                                                                    <|>
                                                                                      return (Nothing,rangeNull)
                                                                      krng <- keyword "con" <|> return rangeNull
                                                                      (c,(crng,doc)) <- docconid
                                                                      return (v,(krng,doc),(c,crng),mbLazyFip)
       exists    <- typeparams
       (pars,prng) <- conPars vis
       mbLazyExpr  <- case mbLazyFip of
                        Nothing  -> return Nothing
                        Just fip -> do  keyword "->"
                                        exp <- blockexpr
                                        return (Just (fip,exp))
       return (makeUserCon con foralls resTp exists pars mbLazyExpr rng (combineRanges [vrng,rng0,rng,lrng,getRange exists,prng]) vis doc)

makeUserCon :: Name -> [UserTypeBinder] -> UserType -> [UserTypeBinder] -> [(Visibility,ValueBinder UserType (Maybe UserExpr),Maybe Int)] -> Maybe (Fip,UserExpr) -> Range -> Range -> Visibility -> String -> (UserCon UserType UserType UserKind, [UserDef])
makeUserCon con foralls resTp exists pars0 mbLazyExpr nameRng rng vis doc
  = (UserCon con exists conParams Nothing mbLazyExpr nameRng rng vis doc arrays
    , if (any (isJust . binderExpr . snd) pars || not (null arrays)) then [creator] else []
    )
  where
    (pars,arrays) = expandArrayFields pars0
    conParams
      = [(vis,par{ binderExpr = Nothing }) | (vis,par) <- pars]
    creator
      = let name = newCreatorName con
            def  = Def binder rng vis (defFun []) InlineAlways doc
            binder    = ValueBinder name () body nameRng nameRng
            body      = Ann (Lam lparams (App (Var con False nameRng) arguments rng) True rng) tpFull rng
            -- the fields of an inline array are not parameters: the array starts empty, with its length and slots given directly,
            -- so a null slot is never a value of the element type outside its constructor
            arrayPart i = or [i >= lenIdx && i <= lenIdx + cap | (_,lenIdx,cap) <- arrays]
            params    = [par{ binderType = (if (isJust (binderExpr par)) then makeOptional (binderType par) else binderType par) }  | (i,(_,par)) <- zip [0..] pars, not (arrayPart i)]
            lparams   = [par{ binderType = Nothing} | par <- params]
            arguments = [(Nothing, if arrayPart i then (case binderExpr par of
                                                          Just e  -> e
                                                          Nothing -> Var (binderName par) False (binderNameRange par))
                                                  else Var (binderName par) False (binderNameRange par))
                        | (i,(_,par)) <- zip [0..] pars]
            tpParams  = [(binderName par, binderType par) | par <- params]
            tpFull    = quantify QForall foralls (TpFun tpParams (makeTpTotal nameRng) resTp rng)
            makeOptional tp = TpApp (TpCon nameTpOptional (getRange tp)) [tp] (getRange tp)
        in def

    isJust (Just{}) = True
    isJust _        = False

-- An inline array field `g : t[n]` is stored as `n+1` ordinary fields: its length (an `int`, initially 0) followed by `n` slots of type `t`.
-- The slots are initially null boxes, so the constructor's creator function can build a value whose arrays are empty.
-- The fields get the positional names `newFieldName i` (1-based), the names an unnamed field gets, so they have no accessors and an interface prints them unnamed.
expandArrayFields :: [(Visibility,ValueBinder UserType (Maybe UserExpr),Maybe Int)] -> ([(Visibility,ValueBinder UserType (Maybe UserExpr))],[(Name,Int,Int)])
expandArrayFields pars
  = expand 0 pars
  where
    expand i [] = ([],[])
    expand i ((vis,par,Nothing):rest)
      = let (fields,arrays) = expand (i+1) rest in ((vis,par):fields, arrays)
    expand i ((vis,par,Just n):rest)
      = let r        = binderRange par
            lenField = par{ binderName = newFieldName (i+1), binderType = TpCon nameTpInt r, binderExpr = Just (Lit (LitInt 0 r)) }
            slot j   = par{ binderName = newFieldName (i+2+j), binderExpr = Just (App (Var nameIFieldNull False r) [] r) }
            (fields,arrays) = expand (i+1+n) rest
        in ((vis,lenField) : [(vis,slot j) | j <- [0..n-1]] ++ fields, (binderName par, i, n) : arrays)

conPars defVis
  =   semiBracesRanged (conBinder defVis)
  <|> parensCommasRng (conBinder defVis)   -- deprecated
  <|> return ([],rangeNull)

conBinder defVis
  = do (vis,vrng)    <- visibility defVis
       (name,rng,tp) <- paramType
       mbArray       <- optionMaybe (do special "["
                                        (n,_) <- integer
                                        special "]"
                                        return (fromInteger n))
       (opt,drng)    <- defaultExpr
       return (vis, ValueBinder name tp opt rng (combineRanges [vrng,rng,getRange tp,drng]), mbArray)
{-
    do (name,rng) <- try (do{ (Var name _ rng) <- variable; keyword ":"; return (name,rng) })
       tp <- ptype <?> "field type"
       return (ValueBinder name tp Nothing rng)
  <|>
    do tp <- ptype <?> "field type"
       return (ValueBinder nameNil tp Nothing (getRange tp))
-}
  <?>
    "constructor field"

constructorId
  = {-
    try ttuple
  <|>
    tlist
  <|>
    -}
    conid
  <?> "constructor"

-----------------------------------------------------------
-- value operations
-----------------------------------------------------------

type Param = (Visibility, ValueBinder UserType (Maybe UserExpr))

-- given a name and an expression, this function generates
-- - a binder for a fresh name (let's say `val x$name$3 = expr; body`), binding the expression
-- - a tail resuming expression i.e. `resume(x$name$3, params...)`
-- TODO add parameters to resume (replace UserExpr by [ValueBinder t e] -> UserExpr)

bindExprToVal :: Name -> Range -> UserExpr -> (UserExpr -> UserExpr, [ValueBinder t e] -> UserExpr)
bindExprToVal opname oprange expr
  =  let fresh    = makeFreshHiddenName "value" opname oprange
         freshVar = (Var fresh False oprange)
         erange   = (getRange expr)
         binder   = (Def (ValueBinder fresh () expr oprange erange) oprange Private DefVal InlineAuto "")
     in (\body -> Bind binder body erange, \params -> freshVar {- \params -> resumeCall freshVar params erange -})


-- Effect definitions
--
-- We don't return a syntactic construction for effects
-- but immediately build the underlying data structures.
-----------------------------------------------------------
-- the following newtypes are used to represent intermediate syntactic
-- structures

-- OpDecl (doc,id,kwdrng,idrng,exists0,pars,prng,mbteff,tres)
data OpDecl = OpDecl { opdeclDoc          :: String,
                          opdeclName         :: Name,
                          opdeclKwRange      :: Range,
                          opdeclNameRange    ::  Range,
                          opdeclIsLinear     :: Bool {-linear-},
                          opdeclSort         :: OperationSort,
                          opdeclExists       :: [TypeBinder UserKind],
                          opdeclParams       :: [(ValueBinder UserType (Maybe UserExpr))],
                          opdeclParamRange   :: Range,
                          opdeclMbEffectType :: (Maybe UserType),
                          opdeclResType      ::  UserType,
                          opdeclRange        :: Range
                        }

-- EffectDeclHeader
-- Todo: we still use "instance" for "named" effects, rename it more consistently
data EffectDecl = EffectDecl {
                        effdeclVisibility :: Visibility,
                        effdeclDefOpVis   :: Visibility,
                        effdeclStart      :: Range,
                        effdeclEffRange   :: Range,
                        effdeclDoc        :: String,
                        effdeclSort       :: DataKind,
                        effdeclIsLinear   :: Bool {-linear-},
                        effdeclIsInstance :: Bool {-instance?-},
                        effdeclIsScoped   :: Bool {-scoped?-},
                        effdeclName       :: Name,
                        effdeclNameRange  :: Range,
                        effdeclTypeParams :: [TypeBinder UserKind],
                        effdeclKind       :: UserKind,
                        effdeclParamRange  :: Range,
                        effdeclExtra        :: EffectExtra,
                        effdeclOpDecls      :: [OpDecl],
                        effdeclRange      :: Range
                    }

data EffectExtra      = EffectExtra   [UserType]  -- extra operation effects besides the regular effect (partial for non-scoped)
                      | EffectReplace [UserType]  -- replace operation effect by these (umbrella type, and partial)


parseEffectDecl :: Visibility -> LexParser EffectDecl
parseEffectDecl dvis =
  do (vis,defvis,vrng,erng,doc,singleShot,sort,isInstance,isScoped) <-
        (try $
          do (vis,defVis,vrng) <-     do { (v,vr) <- visibility dvis; return (v,v,vr) }
                                  <|> do { vr <- keyword "abstract"; return (Public,Private,vr) }
             isInstance <- do { keyword "named"; return True } <|> return False
             isScoped   <- do { specialId "scoped"; return True } <|> return False
             (rng1,singleShot) <- do { rng <- specialId "linear"; return (rng,True) } <|> return (rangeNull,False)
             sort              <- do { specialIdOr "div" ["rec"]; return Retractive } <|> return Inductive
             (rng2,doc)        <- dockeyword "effect"
             let erng = combineRange rng1 rng2
             return (vis,vis,vrng,erng,doc,singleShot,sort,isInstance,isScoped))
     let extra = if sort==Retractive then [TpCon nameTpDiv (combineRanges [vrng,erng])] else []
     (do (effectId,irng) <- typeid
         (tpars,kind,prng) <- typeKindParams
         effectsExtra <- if (not isInstance)
                            then return (EffectExtra extra)
                            else do keyword "in"
                                    tp <- ptype
                                    return (EffectReplace ([tp,TpCon nameTpPartial irng] ++ extra))
                                  <|>
                                    return (if (isScoped) then (EffectExtra extra) -- use regular effect type
                                                          else (EffectReplace ([TpCon nameTpPartial irng]++extra)))
                                    -- todo: still need to add TpNamed for the JavaScript backend?
                                    -- return (Just (TpCon nameTpNamed irng))  -- todo: needed only if not using exn?
         (operations, oprng) <- semiBracesRanged (parseOpDecl singleShot defvis)
         return $ -- trace ("parsed effect decl " ++ show effectId ++ " " ++ show sort ++ " " ++ show singleShot ++ " " ++ show isInstance ++ " " ++ show tpars ++ " " ++ show kind ++ " " ++ show mbInstance) $
          EffectDecl vis defvis vrng erng doc sort singleShot isInstance isScoped effectId irng
                           tpars kind prng effectsExtra operations oprng
      <|>
      do (tpars,kind,prng) <- typeKindParams
         op <- parseOpDecl singleShot vis  -- @(OpDecl (opDoc,opId,krng,idrng,linear,opSort,exists0,pars,prng,mbteff,tres))
         let effectId   = toBasicOperationsName (opdeclName op)
         return $ -- trace ("parsed effect decl " ++ show opId ++ " " ++ show sort ++ " " ++ show singleShot ++ " " ++ show linear ) $
          EffectDecl vis defvis vrng erng doc sort (singleShot || opdeclIsLinear op) False isScoped effectId
                     (extendRange (opdeclNameRange op) (-1)) tpars kind prng (EffectExtra extra) [op] (opdeclRange op)

      )

dockeywordEffect
  = dockeywordOr "effect" ["context", "ambient"]

keywordFun
  = keyword "fun"

dockeywordFun
  = dockeyword "fun"

keywordInject
  = keywordOr "mask" ["inject"]

makeEffectDecl :: EffectDecl -> [TopDef]
makeEffectDecl decl =
  let -- todo: use record operations
      (EffectDecl vis defvis vrng erng doc sort singleShot isInstance isScoped
                    id irng tpars kind prng effectsExtra operations oprng) = decl

      rng     = combineRanges [vrng,erng,irng]

      krng    = rangeHide rng
      grng    = rangeHide (combineRange rng oprng)

      (tparsScoped, tparsNonScoped)
         = if (isScoped)
            then (take 1 tpars, drop 1 tpars)
            else ([], tpars)

      -- effect eff<a,b,c>
      -- infkind:: <_,_,_E,V> -> V
      infkind = case kind of
                 KindNone -> foldr KindArrow
                               (makeKindHandled krng)
                               {- (KindCon (if isInstance then nameKindStar else
                                         if singleShot then nameKindHandled1
                                                       else nameKindHandled) krng) -}
                               (map tbinderKind tpars)
                 _ -> kind
      ename   = TypeBinder id infkind irng rng
      -- effTpH: eff<a,b,c>
      effTpH  = TpApp (TpCon (tbinderName ename) (tbinderRange ename)) (map tpVar tpars) krng
      -- effTp: handled<eff<a,b,c>>
      effTp   = TpApp (TpCon (makeTpHandled isInstance singleShot) (tbinderRange ename)) [effTpH] rng
                {-
                if (isInstance)
                 then effTpH
                 else TpApp (TpCon (if singleShot then nameTpHandled1 else nameTpHandled) (tbinderRange ename))
                       [effTpH] rng
                -}


      -- declare the effect type (for resources, generate a hidden constructor to check the types)
      docEffect  = "effect `:" ++ show id ++ "`\n"
      docx       = doc  -- don't extend the doc with operations as it is shown when hovering with `ctrl`
                   {- memberDoc doc "operations"
                    [ show (opdeclSort op) ++ " " ++ show (toBasicOperationsName (opdeclName op)) ++
                      if null (opdeclParams op) && opdeclSort op == OpVal then ""
                       else "(" ++ concat (intersperse "," [show (binderName par) | par <- opdeclParams op ]) ++ ")"
                    | op <- operations ] -}

      {-
      (effTpDecl,wrapAction)
                = if isInstance
                    then -- Synonym ename tpars (makeTpApp (TpCon nameTpEv rng) [makeTpApp (tpCon hndTpName) (map tpVar tpars) rng] rng) rng vis docx
                         let evTp  = makeTpApp (TpCon nameTpEv krng) [makeTpApp (tpCon hndTpName) (map tpVar tparsNonScoped) krng] krng
                             evName  = newName "ev"
                             evFld = ValueBinder evName evTp Nothing krng grng
                             evCon = UserCon (toConstructorName id) [] [(Private,evFld)] Nothing krng krng Private ""
                         in (DataType ename tpars [evCon] rng vis Inductive (DataDefNormal {-DataDefValue 0 0-}) False docx
                            ,(\action -> Lam [ValueBinder evName Nothing Nothing krng krng]
                                                  (App (action) [(Nothing,App (Var (toConstructorName id) False krng) [(Nothing,Var evName False krng)] krng)] krng)
                                                  krng))
                    else let -- add a private constructor that refers to the handler type to get a proper recursion check
                             hndfld = ValueBinder nameNil hndTp Nothing grng grng
                             hndcon = UserCon (toConstructorName id) [hndEffTp,hndResTp] [(Private,hndfld)] Nothing grng grng Private ""
                         in (DataType ename tpars [hndcon] rng vis Inductive DataDefNormal False docx, \action -> action)
      -}
      -- declare the effect handler type
      kindEffect = KindCon nameKindEffect krng
      kindStar   = KindCon nameKindStar krng
      kindScope  = KindCon nameKindScope krng
      hndName    = id    -- toHandlerName id
      hndTpName  = ename -- TypeBinder hndName KindNone krng krng
      hndEffTp   = TypeBinder (newHiddenName "e") (KindCon nameKindEffect krng) krng krng
      hndResTp   = TypeBinder (newHiddenName "r") kindStar krng krng
      hndTp      = makeTpApp (tpCon hndTpName) (map tpVar (tpars {-NonScoped-} ++ [hndEffTp,hndResTp])) grng

      -- declare the effect tag
      tagName    = toEffectTagName id
      tagDef     = Def (ValueBinder tagName ()
                         (Ann (App (Var nameHTag False krng)
                               -- todo: this needs to be prefixed with the actual module name
                               [(Nothing,Lit (LitString (show id ++ "@" ++ basename (sourceName (rangeSource irng))) krng))]
                               krng)
                          (quantify QForall tpars
                            (makeTpApp (TpCon nameTpHTag krng) [makeTpApp (TpCon hndName krng) (map tpVar tpars{-NonScoped-}) krng] krng))
                         krng)
                        krng krng) krng vis DefVal InlineNever ("// runtime tag for the " ++ docEffect)


      --extendConName = toEffectConName (tbinderName ename)
      {- scopeEff    = TpApp (TpCon nameTpScope krng) [TpVar (tbinderName tb) krng | tb <- tparsScoped] krng
      extraEffects = (if (isScoped && isInstance) then [scopeEff] else [])
                     ++ -}
      -- extraEffects = [] -- if (sort==Retractive) then [TpCon nameTpDiv krng] else []

      -- parse the operations and return the constructor fields and function definitions
      opCount = length operations
      (opFields,opSelects,opDefs,opValDefs)
          = unzip4 $ map (operationDecl opCount vis tparsScoped tparsNonScoped docEffect docx hndName
                                                 id isInstance effectsExtra effTp (tpCon hndTpName)
                                                 ([hndEffTp,hndResTp]))
                                                 (zip [0..opCount-1] (sortBy cmpName operations))
      cmpName op1 op2 = compare (getOpName op1) (getOpName op2)
      getOpName op = show (unqualify (opdeclName op))

      hndFieldCfc= ValueBinder (newHiddenName "cfc")  (TpCon nameTpInt krng) Nothing krng krng -- first field is the control-flow-context for the handler
      hndFields  = [hndFieldCfc] ++ opFields

      hndCon     = UserCon (toHandlerConName hndName) [] [(Private,fld) | fld <- hndFields] Nothing Nothing krng grng vis "" []
      hndTpDecl  = DataType hndTpName (tpars {- tparsNonScoped -} ++ [hndEffTp,hndResTp]) [hndCon] grng vis sort
                   DataDefNormal (DataEffect isInstance singleShot)
                   docx -- ("// handlers for the " ++ docEffect)

      -- declare the handle function

      handleRetTp= TypeBinder (newHiddenName "b") kindStar krng krng
      handleName = toHandleName id
      handleEff  = if (isInstance && not isScoped)
                    then {- if (isScoped)
                           then makeEffectExtend krng scopeEff (tpVar hndEffTp)
                           else -} tpVar hndEffTp
                    else makeEffectExtend krng effTp (tpVar hndEffTp) :: UserType
      scopedTpVars = if isScoped then [TypeBinder (newHiddenName "s") kindScope krng krng] ++ tparsNonScoped
                                 else tpars
      actionTp   = makeTpFun actionArgTp handleEff (tpVar handleRetTp) grng
      handleTp   = quantify QForall (scopedTpVars ++ [handleRetTp,hndEffTp,hndResTp]) $
                   makeTpFun [
                    -- (newName "cfc", TpCon nameTpInt32 krng),
                    (newName "hnd", TpApp (TpCon hndName grng) (map tpVar (scopedTpVars ++ [hndEffTp,hndResTp])) grng),
                    (newName "ret", makeTpFun [(newName "res",tpVar handleRetTp)] (tpVar hndEffTp) (tpVar hndResTp) grng),
                    (newName "action",
                        if (isScoped)
                          then quantify QForall tparsScoped actionTp
                          else actionTp)
                    ] (tpVar hndEffTp) (tpVar hndResTp) grng
      actionArgTp= if isInstance
                    then let hnameTp = TpApp (TpCon nameTpEv krng) [effTpH] krng
                         in [(newName "hname",hnameTp)] -- makeTpApp effTp (map tpVar tpars) rng)]
                    else []
      handleBody = Ann (Lam params handleInner False grng) handleTp grng
      handleInner= App (Var (if isInstance then nameNamedHandle else nameHandle) False grng) arguments grng
      params     = [-- ValueBinder (newName "cfc") Nothing Nothing krng grng,
                    ValueBinder (newName "hnd") Nothing Nothing krng grng,
                    ValueBinder (newName "ret") Nothing Nothing krng grng,
                    ValueBinder (newName "action") Nothing Nothing krng grng]
      arguments  = [(Nothing, Var tagName False krng),
                    -- (Nothing, Var (newName "cfc") False krng),
                    (Nothing, Var (newName "hnd") False krng),
                    (Nothing, Var (newName "ret") False krng),
                    (Nothing, {-wrapAction-} (Var (newName "action") False krng))]
      handleDef  =  Def (ValueBinder handleName () handleBody (rangeHide irng) grng)
                        grng vis (defFun []) InlineNever ("// handler for the " ++ docEffect)

   in [{-DefType effTpDecl,-} DefValue tagDef, DefType hndTpDecl, DefValue handleDef]
         ++ map DefValue opSelects
         ++ map DefValue opDefs
         ++ map DefValue (catMaybes opValDefs)

           -- effInstanceDecls ++
           -- map DefType opTpDecls ++
           -- map DefValue opDefs ++ map DefValue (catMaybes opsValDefs)

effectDecl :: Visibility -> LexParser [TopDef]
effectDecl dvis = do
  decl <- parseEffectDecl dvis
  return $ makeEffectDecl decl

parseOpDecl :: Bool -> Visibility -> LexParser OpDecl
parseOpDecl linear vis = parseValOpDecl vis <|> parseFunOpDecl linear vis

-- effect NAME { val op = ... }
-- TODO annotate the operation as "value operation" to
-- (a) also constrain the definition in the handler to use `val`
-- (b) constrain the use site to use it as a value
parseValOpDecl :: Visibility -> LexParser OpDecl
parseValOpDecl vis =
  do (rng0,doc)   <- (dockeyword "val")
     (id,idrng)   <- identifier
     keyword ":"
     (mbteff,tres) <- tresult
     _ <- case mbteff of
       Nothing  -> return ()
       Just etp -> fail "an explicit effect in result type of an operation is not allowed (yet)"
     let oprng = combineRanges [rng0,idrng,getRange tres]
     return $ OpDecl doc (toValueOperationName id) rng0 idrng True OpVal [] [] idrng mbteff tres oprng

parseFunOpDecl :: Bool -> Visibility -> LexParser OpDecl
parseFunOpDecl linear vis =
  do ((rng0,doc),opSort) <- do rdoc <- dockeywordFun
                               return (rdoc,OpFun)
                           <|>
                            do rdoc <- dockeyword "ctl" <|> dockeyword "control"
                               if (linear)
                                then fail "'ctl' operations are invalid for a linear effect"
                                else return (rdoc,OpControl)
                           <|>
                            do rdoc <- dockeyword "final"
                               keyword "ctl"
                               if (linear)
                                then fail "'final ctl' operations are invalid for a linear effect"
                                else return (rdoc,OpExcept)
                           -- deprecated:
                           <|>
                            do rdoc <- dockeyword "except" <|> dockeyword "brk"
                               if (linear)
                                then fail "'brk' (or 'final ctl') operations are invalid for a linear effect"
                                else return (rdoc,OpExcept)

     (id,idrng)   <- identifier
     exists0      <- typeparams
     (pars,_,prng)  <- declParams False {-allowBorrow-} True {-allowDefaults-}
     keyword ":"
     (mbteff,tres) <- tresult
     _ <- case mbteff of
        Nothing  -> return ()
        Just etp -> -- TODO: check if declared effect is part of the effect type
                    -- return etp
                    fail "an explicit effect in result type of an operation is not allowed (yet)"
     let oprng = combineRanges [rng0,idrng,getRange tres]
     return $ -- trace ("parsed operation " ++ show id ++ " : (" ++ show tres ++ ") " ++ show exists0 ++ " " ++ show pars ++ " " ++ show mbteff) $
              OpDecl doc id rng0 idrng False{-linear-} opSort exists0 pars prng mbteff tres oprng


declParams :: Bool -> Bool -> LexParser ([ValueBinder UserType (Maybe UserExpr)],[ParamInfo],Range)
declParams allowBorrow allowDefaults
  = do (ipars,rng) <- parensCommasRng paramBinder
       let (pars,pinfos) = unzip ipars
       return (pars,pinfos,rng)
  where
    paramBinder
       = do pinfo <- if allowBorrow then paramInfo else return Own
            (name,rng,tp) <- paramType
            (opt,drng)    <- if allowDefaults then defaultExpr else return (Nothing,rangeNull)
            return (ValueBinder name tp opt rng (combineRanges [rng,getRange tp,drng]), pinfo)
      <?> "parameter"

paramInfo :: LexParser ParamInfo
paramInfo
  = do specialOp "^"
       return Borrow
  <|>
    return Own

-- smart constructor for operations
operationDecl :: Int -> Visibility -> [UserTypeBinder] -> [UserTypeBinder] ->
                 String -> String -> Name -> Name -> Bool -> EffectExtra ->
                 UserType -> UserType -> [UserTypeBinder] -> (Int,OpDecl) ->
                 (ValueBinder UserType (Maybe UserExpr), UserDef, UserDef, Maybe UserDef)
operationDecl opCount vis forallsScoped forallsNonScoped docEffect docEffectDecl
              hndName effName isInstance effectsExtra effTp hndTp hndTpVars (opIndex,op)
  = let -- teff     = makeEffectExtend rangeNull effTp (makeEffectEmpty rangeNull)
           foralls  = forallsScoped ++ forallsNonScoped
           -- todo: use record operations
           (OpDecl doc id kwrng idrng linear opSort exists0 pars prng mbteff tres oprng) = op

           rng      = combineRanges [idrng,prng,getRange tres]

           krng     = rangeHide rng
           grng     = krng  -- for generated code

           opEffTps = case effectsExtra of
                        EffectExtra extra    -> [effTp] ++ extra
                        EffectReplace extra  -> extra
           teff0    = foldr (makeEffectExtend krng) (makeEffectEmpty krng) (opEffTps) -- ++ extraEffects)


           nameA    = newName ".a"
           tpVarA   = TpVar nameA krng

           --nameE    = newName ".e"
           --tpBindE  = TypeBinder nameE (KindCon nameKindLabel idrng) idrng idrng

           -- Create the constructor
           -- opName   = toOpTypeName id
           -- opBinder = TypeBinder opName KindNone idrng idrng


           exists   = if (not (null exists0)) then exists0
                       else promoteFree foralls (map (binderType) pars ++ [teff0,tres])
           -- for now add a divergence effect to named effects/resources when there are type variables...
           -- this is too conservative though; we should generate the `ediv` constraint instead but
           -- that is a TODO for now
           teff     = if ((not (null (forallsNonScoped ++ exists)) && isInstance)
                           && all notDiv opEffTps)
                       then makeEffectExtend krng (TpCon nameTpDiv krng) teff0
                       else teff0
                    where
                      notDiv (TpCon name _) = name /= nameTpDiv
                      notDiv _              = True

           -- create a constructor field for the operation as `clauseId : clauseN<a1,..,aN,b,e,r>`
           forallParams= [TpVar (tbinderName par) krng | par <- foralls {-NonScoped-}]
           tpParams    = forallParams ++ [TpVar (tbinderName par) krng | par <- exists]


           makeClauseFieldName :: OperationSort -> Name -> Name
           makeClauseFieldName opSort name
             = makeHiddenName (opSortString opSort) (if (isValueOperationName name) then fromValueOperationsName name else name)

           clauseId    = makeClauseFieldName opSort id
           (clauseName,clauseParsTp)
                       = if (length pars <= 2) -- set by std/core/hnd
                          then (nameTpClause (length pars), [binderType par | (par) <- pars])
                          else (nameTpClause 1,
                                [makeTpApp (TpCon (nameTpTuple (length pars)) krng)    -- as tuple on clause1
                                           [binderType par | (par) <- pars] krng])

           clauseRhoTp = makeTpApp (TpCon clauseName krng)
                                   (clauseParsTp ++ [tres]
                                     ++ [makeTpApp hndTp (map tpVar foralls {-NonScoped-}) krng]
                                     ++ map tpVar hndTpVars)
                                   krng
           clauseTp    = quantify QForall (exists {-++ forallsScoped-}) $ clauseRhoTp

           conField    = -- trace ("con field: " ++ show clauseId) $
                         ValueBinder clauseId clauseTp Nothing  krng krng

           -- create an operation selector explicitly so we can hide the handler constructor
           selectId    = toOpSelectorName id
           opSelect = let def       = Def binder krng vis (defFun [Borrow]) InlineAlways ("// select `" ++ show id ++ "` operation out of " ++ docEffect)
                          nameRng   = krng
                          binder    = ValueBinder selectId () body nameRng nameRng
                          body      = Ann (Lam [hndParam] innerBody False grng) fullTp grng
                          fullTp    = quantify QForall (foralls ++ exists ++ hndTpVars) $
                                      makeTpFun [(hndArg,makeTpApp hndTp (map tpVar (foralls{-NonScoped-} ++ hndTpVars)) grng)]
                                                 (makeTpTotal grng) clauseRhoTp grng

                          hndArg    = newName "hnd"
                          hndParam  = ValueBinder hndArg Nothing Nothing krng grng

                          innerBody = Case (Var hndArg False grng) [branch] False grng
                          branch    = Branch (PatCon (toHandlerConName hndName) patterns grng grng)
                                             [Guard guardTrue (Var clauseId False grng)]
                          i          = opIndex
                          fieldCount = opCount + 1 -- for the cfc field
                          patterns  = [(Nothing,PatWild grng) | _ <- [0..i]]  -- up to i due to cfc field
                                      ++ [(Nothing,PatVar (ValueBinder clauseId Nothing (PatWild grng) grng grng))]
                                      ++ [(Nothing,PatWild grng) | _ <- [i+2..fieldCount-1]]
                      in def

           docDef = (if null doc then "" else doc ++ "\n") ++
                    if isValueOperationName id
                      then "// Call the `val " ++ show (fromValueOperationsName id) ++ "` operation of the " ++ docEffect
                      else "// Call the `" ++ show opSort ++ " " ++ show id ++ "` operation of the " ++ docEffect

           -- create a typed perform wrapper: fun op(x1:a1,..,xN:aN) : <l> b { performN(evv-at(0),clause-op,x1,..,xN) }
           opDef  = let def       = Def binder idrng vis (defFun []) InlineAlways docDef
                        nameRng   = rangeHide idrng
                        binder    = ValueBinder id () body nameRng nameRng
                        body      = Ann (Lam lparams innerBody False krng) tpFull krng

                        hasExists = (length exists==0)
                        innerBody
                          = App perform (
                               [(Nothing, if isInstance
                                           then Var resourceName False krng
                                                {- Case (Var resourceName False krng)
                                                 [Branch (PatCon (toConstructorName effName)
                                                                 [(Nothing,PatVar (ValueBinder (newName "ev") Nothing (PatWild krng) krng grng))]
                                                                 krng grng)
                                                         [Guard guardTrue (Var (newName "ev") False krng)]
                                                 ] grng -}
                                           else App (Var nameEvvAt False krng) [(Nothing,zeroIdx)] krng),
                                (Nothing, Var selectId False krng)]
                               ++ arguments) grng


                        zeroIdx        = App (Var nameInternalSSizeT False krng) [(Nothing,Lit (LitInt 0 krng))] krng
                        resourceName   = newHiddenName "hname"
                        resourceTp     = case effTp of
                                           TpApp _ [effTpH] _ -> TpApp (TpCon nameTpEv krng) [effTpH] krng -- effTp
                                           _                  -> failure "Syntax.Parse.operationDecl: expecting handled<effect_type>"
                        resourceBinder = ValueBinder resourceName resourceTp Nothing krng grng
                        perform        = Var (namePerform (length pars)) False krng

                        params0   = [par{ binderType = (if (isJust (binderExpr par)) then makeOptional (binderType par) else binderType par) }  | par <- pars] -- TODO: visibility?
                        params    = (if (isInstance) then [resourceBinder] else []) ++ params0
                        arguments = [(Nothing,Var (binderName par) False (binderNameRange par)) | par <- params0]

                        lparams   = [par{ binderType = Nothing} | par <- params]
                        tplparams = [(binderName par, binderType par) | par <- params]
                        tpFull    = quantify QForall (foralls ++ exists) (TpFun tplparams teff tres grng)

                        makeOptional tp = TpApp (TpCon nameTpOptional (getRange tp)) [tp] (getRange tp)
                        isJust (Just{}) = True
                        isJust _        = False
                    in def

           -- create a temporary value definition for type checking
           opValDef = if isValueOperationName id then
                         let opName  = fromValueOperationsName id
                             qualTpe = promoteType (TpApp (TpCon nameTpValueOp krng) [teff,tres] krng)
                             phantom = Var nameValueOp False krng -- App (Var namePhantom False krng) [] krng
                             annot   = Ann phantom qualTpe krng
                         in Just $ Def (ValueBinder opName () annot (rangeHide idrng) krng)
                                        idrng vis DefVal InlineNever docDef

                       else Nothing

           in (conField,opSelect,opDef,opValDef) -- (opsConDef,opTpDecl,opDef,opValDef)



-----------------------------------------------------------
-- Value definitions
-----------------------------------------------------------

pureDecl :: Visibility -> LexParser UserDef
pureDecl dvis
  = do pdecl
          <- try $ do (vis,vrng) <- visibility dvis
                      inline <- parseInline
                      (do (rng,doc) <- dockeyword "val" -- return (vis,vrng,rng,doc,inline,True)
                          return (valDecl (combineRange vrng rng) doc vis inline)
                       <|>
                       do (fip,frng) <- parseTailFip
                          (rng,doc)  <- dockeywordFun  -- return (vis,vrng,rng,doc,inline,False)
                          return (funDecl True (combineRanges [vrng,frng,rng]) doc vis inline fip)
                       <|>
                       do keyword "fn"
                          fail "hint: use 'fun' to start a named function definition (and 'fn' for anonymous functions)")
       -- (if isVal then valDecl else funDecl) (combineRange vrng rng) doc vis inline
       -- valueDecl vrng vis <|> functionDecl vrng vis
       pdecl

parseFipAlloc :: LexParser (FipAlloc,Range)
parseFipAlloc
  = parens (  (do (num,rng) <- integer
                  return (AllocAtMost (fromInteger num),rng))
           <|> do rng <- specialId "n"
                  return (AllocFinitely,rng))
      <|> return (AllocAtMost 0,rangeNull)

parseTailFip :: LexParser (Fip,Range)
parseTailFip
  = do (isTail,rng)  <-  do rng <- specialId "tail"
                            return (True,rng)
                        <|> return (False,rangeNull)
       parseFipEx rng isTail

parseFip :: LexParser (Fip,Range)
parseFip
  = parseFipEx rangeNull False

parseFipEx :: Range -> Bool -> LexParser (Fip,Range)
parseFipEx rng0 isTail
  = do rng1 <- specialId "fip"
       (alloc,rng2) <- parseFipAlloc
       when isTail $ pwarningMessage "a 'fip' function implies already 'tail'" rng1
       return (Fip alloc, combineRanges [rng0,rng1,rng2])
  <|>
    do rng1 <- specialId "fbip"
       (alloc,rng2) <- parseFipAlloc
       return (Fbip alloc isTail, combineRanges [rng0,rng1,rng2])
  <|>  return (NoFip isTail, rangeNull)

functionDecl toplevel vrng vis
  = do pdecl <- try $ do inline <- parseInline
                         (fip,rng1) <- parseTailFip
                         (rng2,doc) <- dockeywordFun
                         return (funDecl toplevel (combineRanges [vrng,rng1,rng2]) doc vis inline fip)
       pdecl

varDecl
  = do (vrng,doc) <- dockeyword "var"
       bind <- pbinder vrng
       keyword ":="
       body <- blockexpr
       return (Def (bind body) (combineRanged vrng body) Private DefVar InlineNever doc)


valDecl rng doc vis inline
  = do bind <- pbinder rng
       keyword "="
       body <- blockexpr
       return (Def (bind body) (combineRanged rng body) vis DefVal inline doc)

funDecl toplevel rng doc vis inline fip
  = do spars <- squantifier
       -- tpars <- aquantifier  -- todo: store somewhere
       (name,nameRng) <- funid
       (tpars,pars,pinfos,parsRng,mbtres,preds,ann) <- funDef True {-allowBorrow-} True {- allow implicits -}
       body   <- bodyexpr
       let fun = promote spars tpars preds mbtres
                  (Lam pars body toplevel (combineRanged rng body))
       return (Def (ValueBinder name () (ann fun) nameRng (combineRange nameRng parsRng)) (combineRanged rng fun) vis
                       (defFunEx pinfos fip) inline doc)

-- fundef: forall parameters, parameters, (effecttp, resulttp), annotation
funDef :: Bool -> Bool -> LexParser ([TypeBinder UserKind],[ValueBinder (Maybe UserType) (Maybe UserExpr)], [ParamInfo], Range, Maybe (Maybe UserType, UserType),[UserType], UserExpr -> UserExpr)
funDef allowBorrow allowImplicits
  = do tpars  <- typeparams
       (pars, pinfos, transform, rng) <- parameters allowBorrow True {-allowDefault-} allowImplicits
       resultTp <- annotRes
       preds <- {- do keyword "with"
                   parens (many1 predicate)
                <|> -} return []
       return (tpars,pars,pinfos,rng,resultTp,preds,transform)

annotRes :: LexParser (Maybe (Maybe UserType,UserType))
annotRes
  = do (teff,tres) <- annotResult
       return (Just (Just teff, tres))
  <|>
    return Nothing

annotResult :: LexParser (UserType,UserType)
annotResult
  = do keyword ":"
       tresultTotal

typeparams
  = do tbinds <- angles tbinders
       return tbinds
  <|>
    do return []


parameters :: Bool -> Bool -> Bool -> LexParser ([(ValueBinder (Maybe UserType) (Maybe UserExpr))], [ParamInfo], UserExpr -> UserExpr, Range)
parameters allowBorrow allowDefaults allowImplicits = do
  (results, rng) <- parensCommasRng (parameter allowBorrow allowDefaults allowImplicits)
  let (binders, pinfos, transforms) = unzip3 results
      transform = appEndo $ foldMap Endo transforms  -- right-to-left so the left-most parameter matches first
  -- TODO: check correct parameter order: normal, named, implicit
  pure (binders, pinfos, transform, rng)

parameter :: Bool -> Bool -> Bool -> LexParser (ValueBinder (Maybe UserType) (Maybe UserExpr), ParamInfo, UserExpr -> UserExpr)
parameter allowBorrow allowDefaults allowImplicits = do
  pinfo <- if allowBorrow then paramInfo else return Own
  (binder,transform) <- if allowImplicits then parImplicit <|> parNormal allowDefaults else parNormal allowDefaults
  return (binder, pinfo, transform)

parNormal :: Bool -> LexParser (ValueBinder (Maybe UserType) (Maybe UserExpr), UserExpr -> UserExpr)
parNormal allowDefaults
  =  do pat <- patAtom
        tp  <- optionMaybe typeAnnotPar
        (opt,drng) <- if allowDefaults then defaultExpr
                                       else return (Nothing,rangeNull)

        let rng = case pat of
                    PatVar binder -> getRange (binderExpr binder)
                    _ -> getRange pat
            binder name nameRng = ValueBinder name tp opt nameRng (combineRanges [rng, getRange tp, drng])
        case pat of
          -- treat PatVar and PatWild as special cases to avoid unnecessary match expressions
          PatVar (ValueBinder name Nothing (PatWild _) nameRng rng) -- binder   | PatWild nameRng <- binderExpr binder  ->
            -> return (binder name nameRng, id)
          PatWild nameRng
            -> do let name = uniqueRngHiddenName nameRng "_wildcard"
                  return (binder name nameRng, id)
          pat
            -> do -- transform (fun (pattern) { body }) --> fun(.pat_X_Y) { match(.pat_X_Y) { pattern -> body }}
                  let name = uniqueRngHiddenName rng "pat"
                      transform (Lam binders body tl lambdaRng) = Lam binders (Case (Var name False rng)
                                                                              [Branch pat [Guard guardTrue body]] False rng) tl lambdaRng
                      transform (Ann body tp rng) = Ann (transform body) tp rng
                      transform (Parens body name pre rng) = Parens (transform body) name pre rng
                      transform _ = failure "Syntax.Parse.parameter: unexpected function expression in parameter match transform"
                  return (binder name rng, transform)

parImplicit :: LexParser (ValueBinder (Maybe UserType) (Maybe UserExpr), UserExpr -> UserExpr)
parImplicit
  = do (unpack,qname,rng) <- try $ (do unpack      <- do { keyword "."; return True } <|> return False
                                       (qname,rng) <- qidentifier
                                       if not (isImplicitParamName qname)
                                         then fail "unexpected implicit parameter name"
                                         else return (unpack,qname,rng)
                                    <?> "implicit parameter name")
       tp <- optionMaybe typeAnnotPar
       let unpackExpr = if unpack
                          then Just (Parens (Var (unqualifyFull qname) False rng) nameNil "" rng) -- encode .? as a default value assuming it is a type name
                          else Nothing
       return (ValueBinder qname tp unpackExpr (combineRange rng (getRange tp)) rng, id)

paramid = identifier <|> wildcard

defaultExpr
  = do krng <- keyword "="
       e <- expr
       return (Just e, combineRanged krng e)
  <|>
    return (Nothing,rangeNull)


{--------------------------------------------------------------------------
  Statements
--------------------------------------------------------------------------}

block :: LexParser UserExpr
block
  = do rng1 <- lcurly
       many semiColon
       stmts1 <- semis statement
       stmts2 <- do rng2 <- keyword "return"
                    e <- expr
                    many semiColon
                    return [StatExpr (makeReturn rng2 e)]
                 <|>
                    return []
       rng2 <- rcurly
       let localize = case anyStatVar stmts1 of
                        Just def -> [StatFun (localScope def)]
                        _        -> []
           stats = localize ++ stmts1 ++ stmts2
       case (reverse stats) of
         (StatExpr exp:_) -> return (Parens (foldr combine exp (init stats)) nameNil "" (combineRange rng1 rng2))
         []               -> return (Var nameUnit False (combineRange rng1 rng2))
         _                -> fail "Last statement in a block must be an expression"
  where
    anyStatVar (StatVar def:_) = Just def
    anyStatVar (_:rest)        = anyStatVar rest
    anyStatVar _               = Nothing


    localScope :: UserDef -> UserExpr -> UserExpr
    localScope vdef exp = let erng = getRange exp
                              drng = getRange vdef
                              nrng = binderNameRange (defBinder vdef)
                          in App (Var nameRunLocal False (rangeHide nrng))
                                  [(Nothing,Lam [] exp False erng)]
                                  drng

    combine :: Statement -> UserExpr -> UserExpr
    combine (StatFun f) exp   = f exp
    combine (StatExpr e) exp  = let r = getRange e
                                in Bind (Def (ValueBinder (newName "_") () e r r) r Private DefVal InlineAuto "") exp r
    combine (StatVar def) exp = let (ValueBinder name () expr nameRng rng) = defBinder def
                                in  App (Var nameLocalVar False (rangeHide rng))
                                        -- put parens over the lambda so it comes later during type inference (so the type of expr can be propagated in)
                                        -- see test/ambient/ambient3 -- todo: is this still the case?
                                        [(Nothing, expr),
                                         (Nothing, Parens (Lam [ValueBinder name Nothing Nothing nameRng nameRng] exp False  (combineRanged def exp)) name "var" nameRng)]
                                         (combineRanged rng exp)

makeReturn r0 e
  = let r = getRange e
    in App (Var nameReturn False r0) [(Nothing,e)] (combineRange r0 r)

data Statement = StatFun (UserExpr -> UserExpr)
               | StatExpr UserExpr
               | StatVar UserDef

statement :: LexParser Statement
statement
  = do funs <- many1 (functionDecl False rangeNull Private)
       return (StatFun (\body -> Let (DefRec funs) body (combineRanged funs body)))
  <|>
    do fun <- localValueDecl -- <|> localUseDecl <|> localUsingDecl
       return (StatFun fun) -- (\body -> -- Let (DefNonRec val) body (combineRanged val body)
                            --              Bind val body (combineRanged val body)  ))
  <|>
    do var <- varDecl
       return (StatVar var) -- (StatFun (\body -> Bind var body (combineRanged var body)))
  <|>
    do f <- withstat
       (do keyword "in"
           e <- blockexpr
           return (StatExpr (f e))
        <|>
           return (StatFun f))
  <|>
    do exp <- basicexpr <|> returnexpr
       return (StatExpr exp)
       {-
       case exp of
         Var name _ rng -> do ann <- typeAnnotation
                              keyword "="
                              e <- expr
                              let val = Def (ValueBinder name () (ann e) rng (combineRanged rng e)) (combineRanged rng e) Private DefVal ""
                              return (StatFun (\body -> Bind val body (combineRanged rng body)))
                           <|>
                           return (StatExpr exp)
         _              -> return (StatExpr exp)
      -}

localValueDecl
  = do krng <- keyword "val"
       pat  <- pattern

       keyword "="
       e    <- blockexpr
       let bindVar binder mbTp rng
            = let annexpr = case mbTp of
                              Just tp -> Ann e (promoteType tp) rng
                              Nothing -> e
                  vbinder = ValueBinder (binderName binder) () annexpr (binderNameRange binder) (binderRange binder)
              in \body -> Bind (Def vbinder rng Private DefVal InlineAuto "") body (combineRanged krng body)
       case unParens (pat) of
         PatVar (binder@ValueBinder{ binderExpr = PatWild _ })
           -> return $ bindVar binder (binderType binder) (binderRange binder)
         PatAnn (PatVar (binder@ValueBinder{ binderExpr = PatWild _})) tp rng
           -> return $ bindVar binder (Just tp) rng
         _ -> return $ \body -> Case e [Branch pat [Guard guardTrue body]]  False (combineRanged krng body)

  where
    unParens (PatParens p _) = unParens (p)
    unParens p               = p

{-
localUseDecl
  = do krng <- keyword "use"
       warnDeprecated "use" "with"
       par  <- parameter False
       keyword "="
       e    <- blockexpr
       return $ applyToContinuation krng [promoteValueBinder par] e
  where
    promoteValueBinder binder
      = case binderType binder of
          Just tp -> binder{ binderType = Just (promoteType tp)}
          _ -> binder

localUsingDecl
  = do krng <- keyword "using"
       warnDeprecated "using" "with"
       e    <- blockexpr
       return $ applyToContinuation krng [] e
-}
withstat :: LexParser (UserExpr -> UserExpr)
withstat
  = do krng <- keyword "with"
       (do (par, _, transform) <- try $ do x <- parameter False{-allowBorrow-} False{-allowDefault-} False{-allowImplicit-}
                                           (keyword "=" <|> keyword "<-")
                                           return x
           e <- basicexpr <|> handlerExprWith krng HandlerInstance
           pure $ applyToContinuation krng [promoteValueBinder par] $ transform e
        <|>
        do e <- basicexpr <|> handlerExprWith krng HandlerNormal
           return (applyToContinuation krng [] e)
        )
  where
     promoteValueBinder binder
       = case binderType binder of
           Just tp -> binder{ binderType = Just (promoteType tp)}
           _ -> binder

applyToContinuation wrng params expr body
  = let lam = Lam params body False (combineRanged wrng body)
        fun = Parens lam (newName "with") "expr" wrng -- Parens makes it last in type inference so types can better propagate (ambients/heap1) (todo: no longer the case right?)
        funarg = [(Nothing,fun)]
        fullrange = combineRanged wrng fun
    in case unParens expr of
        App f args range -> App f (args ++ funarg) fullrange
        atom             -> App atom funarg fullrange
  where
    unParens (Parens p _ _ _) = unParens (p)
    unParens p                = p

typeAnnotation :: LexParser (UserExpr -> UserExpr)
typeAnnotation
  = do tp <- typeAnnot
       return (\e -> Ann e tp (combineRanged e tp))
  <|>
    return id

{--------------------------------------------------------------------------
  Expressions
--------------------------------------------------------------------------}
bodyexpr :: LexParser UserExpr
bodyexpr
  = blockexpr
  <|>
    do keyword "->" -- <|> keyword "="
       -- pwarningMessage "using '->' is deprecated, it can be left out."
       blockexpr

blockexpr :: LexParser UserExpr   -- like expr but a block `{..}` is interpreted as statements
blockexpr
  = withexpr <|> bfunexpr <|> returnexpr <|> valexpr <|> basicexpr
  <?> "expression"

expr :: LexParser UserExpr
expr
  = withexpr <|> funexpr <|> returnexpr <|> valexpr <|> basicexpr
  <?> "expression"

basicexpr :: LexParser UserExpr
basicexpr
  = ifexpr <|> fnexpr <|> matchexpr <|> handlerExpr <|> opexpr
  <?> "(basic) expression"

withexpr :: LexParser UserExpr
withexpr
  = do f <- withstat
       keyword "in"
       e <- blockexpr
       return (f e)

valexpr :: LexParser UserExpr
valexpr
  = do f <- localValueDecl
       keyword "in"
       e <- expr
       return (f e)


bfunexpr
  = block <|> lambda ["fun"]

funexpr
  = funblock <|> lambda ["fun"]

fnexpr
  = lambda []

funblock
  = do exp <- block
       return (Lam [] exp False (getRange exp))

lambda alts
  = do rng <- keyword "fn" -- keywordOr "fn" alts
       spars <- squantifier
       (tpars,pars,_,parsRng,mbtres,preds,ann) <- funDef False {-allowBorrow-} True {-allow implicits-}
       body <- bodyexpr
       let fun = promote spars tpars preds mbtres
                  (Lam pars body False (combineRanged rng body))
       return (ann (Parens fun (newName "fn") "" rng))

ifexpr
  = do rng <- do keyword "if"
       tst <- ntlexpr
       (texpr,eexprs,eexpr) <-
           do texpr <- returnexpr
              return (texpr, [], Var nameUnit False (after (getRange texpr)))
           <|>
           do texpr   <- thenexpr rng
              eexprs  <- many elif
              eexpr   <- do keyword "else"
                            blockexpr
                          <|>
                            return (Var nameUnit False (after (combineRanged texpr (map snd eexprs))))
              return (texpr,eexprs,eexpr)


       let fullMatch = foldr match eexpr ((tst,texpr):eexprs)
                     where
                       match (tst,texpr) eexpr
                        = let r = rangeNull
                          in  Case tst [Branch (PatCon nameTrue [] r r) [Guard guardTrue texpr]
                                       ,Branch (PatCon nameFalse [] r r) [Guard guardTrue eexpr]]
                                       False (combineRanged tst eexpr)

       return fullMatch
  where
    elif
      = do rng <- keyword "elif"
           tst <- ntlexpr -- parens expr
           texpr <- thenexpr rng
           return (tst,texpr)

    thenexpr rng
      = do keyword "then"
           blockexpr
        <|>
        do pos <- getPosition
           expr <- blockexpr
           pwarning ("warning " ++ show pos ++ ": using an 'if' without 'then' is deprecated.\n  hint: add the 'then' keyword.") rng
           return expr

returnexpr
  = do rng <- keyword "return"
       exp <- expr
       return (makeReturn rng exp)


matchexpr :: LexParser UserExpr
matchexpr
  = do lazy <- option False (do { specialId "lazy"; return True })
       rng <- keyword "match"
       tst <- ntlexpr  -- allows tuples for multi pattern match
       (branches,rng2) <- semiBracesRanged1 branch
       return (Case tst branches lazy (combineRange rng rng2))
  <|> handlerExpr

-- TODO: fix parsing of handlers to match the grammar precisely
handlerExpr
  = do (rng0,hsort,override)
           <- do { rng <- keyword "named"; return (rng,HandlerInstance,HandlerNoOverride) }
              <|>
              do { rng <- keyword "override"; return (rng,HandlerNormal,HandlerOverride)}
              <|>
              return (rangeNull,HandlerNormal,HandlerNoOverride)

       (do rng1 <- keyword "handle"
           let rng = combineRange rng0 rng1
           mbEff <- handlerEffect
           scoped  <- do { specialId "scoped"; return HandlerScoped } <|> return HandlerNoScope
           arg  <- ntlexpr -- parens argument
           expr <- handlerClauses rng mbEff scoped override hsort
           return (App expr [(Nothing,arg)] (combineRanged rng expr))
        <|>
        do rng1 <- keyword "handler"
           let rng = combineRange rng0 rng1
           mbEff <- handlerEffect
           scoped  <- do { specialId "scoped"; return HandlerScoped } <|> return HandlerNoScope
           handlerClauses rng mbEff scoped override hsort
        <|>
           if rangeIsNull rng0
             then fail ""
             else handlerClauses rng0 Nothing HandlerNoScope override hsort)


handlerExprWith rng HandlerInstance
  = do rng0 <- keyword "named"
       rng1 <- keyword "handler"
       let rng = combineRange rng0 rng1
       mbEff  <- handlerEffect
       scoped <- do { specialId "scoped"; return HandlerScoped } <|> return HandlerNoScope
       handlerClauses rng mbEff scoped HandlerNoOverride HandlerInstance

handlerExprWith rng HandlerNormal
  = do (rng0,override)  <- do{ rng <- keyword "override"; return (rng,HandlerOverride) } <|> return (rangeNull,HandlerNoOverride)
       rng1   <- keyword "handler" <|> return rangeNull
       let rng = combineRange rng0 rng1
       mbEff  <- handlerEffect
       scoped <- do { specialId "scoped"; return HandlerScoped } <|> return HandlerNoScope
       handlerClauses rng mbEff scoped override HandlerNormal


handlerEffect
  = do { eff <- angles ptype; return (Just (promoteType eff)) } <|> return Nothing

handlerClauses :: Range -> Maybe UserType -> HandlerScope -> HandlerOverride -> HandlerSort -> LexParser UserExpr
handlerClauses rng mbEff scoped override hsort
  = do (clausesAndBinders,rng2) <- opClauses
       let fullrange = combineRanges [rng,rng2]
       let (clauses, binders) = extractBinders clausesAndBinders
       (reinit,ret,final,ops) <- partitionClauses clauses rng
       handler <- case (mbEff,ops) of
                   (Nothing,[]) -- no ops, and no annotation: this is not a handler; just apply return
                     -> do -- TODO: error on override/scoped/instance?
                           let handlerX f = Lam [ValueBinder (newHiddenName "action") Nothing Nothing rng rng]
                                                   (f (Var (newHiddenName "action") False rng)) False fullrange
                               retExpr = case ret of
                                           Nothing -> id
                                           Just f  -> \actionExpr -> App f [(Nothing,App actionExpr [] fullrange)] fullrange
                           return (binders $ handlerX retExpr)
                   _ -> do let handlerX = Handler hsort scoped override Nothing mbEff [] reinit ret final ops rng fullrange
                           return (binders handlerX)
       return $ applyMaybe fullrange reinit final handler

applyMaybe :: Range -> Maybe UserExpr -> Maybe UserExpr -> UserExpr -> UserExpr
applyMaybe rng Nothing Nothing f  = f
applyMaybe rng reinit final f
  = Lam [ValueBinder (newHiddenName "act") Nothing Nothing rng rng] bodyI False rng
  where
    bodyI = case reinit of
              Nothing  -> bodyF
              Just ini -> App (Var nameInitially False rng) [(Nothing,ini),(Nothing,Lam [] bodyF False rng)] rng

    bodyF = case final of
              Nothing  -> applyH
              Just fin -> App (Var nameFinally False rng) [(Nothing,fin),(Nothing,Lam [] applyH False rng)] rng

    applyH = App f [(Nothing,Var (newHiddenName "act") False rng)] rng


data Clause = ClauseRet UserExpr
            | ClauseFinally UserExpr
            | ClauseInitially UserExpr
            | ClauseBranch UserHandlerBranch

instance Ranged Clause where
  getRange (ClauseRet e) = getRange e
  getRange (ClauseFinally e) = getRange e
  getRange (ClauseInitially e) = getRange e
  getRange (ClauseBranch e) = getRange e

extractBinders :: [(Clause, Maybe (UserExpr -> UserExpr))] -> ([Clause], UserExpr -> UserExpr)
extractBinders = foldr extractBinder ([], id) where
  extractBinder (clause, Nothing) (cs, binders) = (clause : cs, binders)
  extractBinder (clause, Just binder) (cs, binders) = (clause : cs, binders . binder)

partitionClauses ::  [Clause] -> Range -> LexParser (Maybe UserExpr,Maybe UserExpr,Maybe UserExpr,[UserHandlerBranch])
partitionClauses clauses rng
  = do let (reinits,rets,finals,ops) = separate ([],[],[],[]) clauses
       ret <- case rets of
                [r] -> return (Just r)
                []  -> return Nothing
                _   -> fail "There can be be at most one 'return' clause in a handler body"
       final <- case finals of
                [f] -> return (Just f)
                []  -> return Nothing
                _   -> fail "There can be be at most one 'finally' clause in a handler body"
       reinit <- case reinits of
                   [i] -> return (Just i)
                   []  -> return Nothing
                   _   -> fail "There can be at most one 'initially' clause in a handler body"
       return (reinit,ret,final,reverse ops)
  where
    separate acc [] = acc
    separate (reinits,rets,finals,ops) (clause:clauses)
      = case clause of
          ClauseRet r -> separate (reinits,r:rets,finals,ops) clauses
          ClauseFinally f -> separate (reinits,rets,f:finals,ops) clauses
          ClauseInitially i -> separate (i:reinits,rets,finals,ops) clauses
          ClauseBranch op   -> separate (reinits,rets,finals,op:ops) clauses

-- either a single op without braces, or multiple ops within braces
opClauses :: LexParser ([(Clause, Maybe (UserExpr -> UserExpr))],Range)
opClauses
  =   semiBracesRanged handlerOpX
  <|> singleOp
  <|> do lparen
         fail "unexpected '(': local parameters are no longer supported, use a local 'var' instead"
  <|> return ([],rangeNull)
  where
    singleOp
      = do (op, bind) <- handlerOp
           return ([(op, bind)], getRange op)

handlerOpX :: LexParser (Clause, Maybe (UserExpr -> UserExpr))
handlerOpX
  = do rng <- specialId "finally"
       optional ( parens (return ()) )
       expr <- bodyexpr
       return (ClauseFinally (Lam [] expr False (combineRanged rng expr)), Nothing)
  <|>
    do rng <- specialId "initially"
       (name,prng,tp) <- (parens $
                          do (name,prng) <- paramid
                             tp         <- optionMaybe typeAnnotPar
                             return (name,prng,tp))
                         <|> return (newName "_",rng,Nothing)
       expr <- bodyexpr
       return (ClauseInitially (Lam [ValueBinder name tp Nothing prng (combineRanged rng tp)] expr False (combineRanged rng expr)), Nothing)
  <|>
    handlerOp


-- returns a clause and potentially a binder as transformation on the handler
handlerOp :: LexParser (Clause, Maybe (UserExpr -> UserExpr))
handlerOp
  = do rng <- keyword "return"
       (name,prng,tp) <- do (name,prng) <- paramid
                            pwarningMessage "'return x' is deprecated; use 'return(x)' instead." prng
                            tp         <- optionMaybe typeAnnotPar
                            return (name,prng,tp)
                        <|>
                        (parens $
                         do (name,prng) <- paramid
                            tp         <- optionMaybe typeAnnotPar
                            return (name,prng,tp))
       expr <- bodyexpr
       return (ClauseRet (Parens (Lam [ValueBinder name tp Nothing prng (combineRanged prng tp)] expr False (combineRanged rng expr)) (newName "return") "" rng), Nothing)
  -- TODO is "raw" needed for value definitions?
  <|>
    do keyword "val"
       (name, nameRng) <- qidentifier
       keyword "="
       expr <- blockexpr
       let (binder,resumeExpr) = bindExprToVal name nameRng expr
       return (ClauseBranch (HandlerBranch (toValueOperationName name) [] (resumeExpr []) OpVal nameRng nameRng), Just binder)
  <|>
    do opSort <- do keyword "fun"
                    return OpFun
                 <|>
                 do keywordOr "ctl" ["control"]
                    return OpControl
                 <|>
                 do keyword "final"
                    keyword "ctl"
                    return OpExcept
                 <|>
                 do keyword "raw"
                    keyword "ctl"
                    return OpControlRaw
                 <|>
                 -- deprecated
                 do keyword "except" <|> keyword "brk"
                    return OpExcept
                 <|>
                 do keyword "rcontrol" <|> keyword "rawctl"
                    return OpControlRaw
                 <|>
                 -- deprecated
                 do lookAhead qidentifier
                    return OpControlErr
       (name, nameRng) <- qidentifier
       if opSort == OpControlErr then
        pwarningMessage "using a bare operation is deprecated.\n  hint: start with 'val', 'fun', 'brk', or 'ctl' instead." nameRng
       else return ()
       (oppars,prng) <- opParams
       expr <- bodyexpr
       let rexpr  = expr -- if (resumeKind /= ResumeTail) then expr else resumeCall expr pars nameRng
       return (ClauseBranch (HandlerBranch name oppars rexpr opSort nameRng (combineRanges [nameRng,prng])), Nothing)

opParams :: LexParser ([ValueBinder (Maybe UserType) ()],Range)
opParams
  = parensCommasRng opParam <|> return ([],rangeNull)

opParam :: LexParser (ValueBinder (Maybe UserType) ())
opParam
  = do (name,rng) <- paramid
       tp <- optionMaybe typeAnnot
       return (ValueBinder name tp () rng (combineRanged rng tp))


handlerPar :: LexParser (ValueBinder (Maybe UserType) ())
handlerPar
  = do (name,rng) <- identifier
       tp <- optionMaybe typeAnnot
       return (ValueBinder name tp () rng (combineRanged rng tp))

-- default return clause: return x -> x
handlerReturnDefault :: Range -> UserExpr
handlerReturnDefault rng
  = let xname = newHiddenName "x"
        xbind = ValueBinder xname Nothing Nothing rng rng
        xvar  = Var xname False rng
    in Lam [xbind] xvar False rng


{--------------------------------------------------------------------------
  Branches
--------------------------------------------------------------------------}
branch
  = do pat  <- pattern
       grds <- guards
       return (Branch pat grds)
  <?> "pattern match"

guards :: LexParser [UserGuard]
guards
  = many1 guardBar
  <|>
    do keyword "->"
       exp <- blockexpr
       return [Guard guardTrue exp]
  <|>
    do exp <- block
       pwarningMessage "use '->' for pattern matches" (getRange exp)
       return [Guard guardTrue exp]

guardBar
  = do bar  <?> "guard condition \"|\""
       grd  <- pguardTest
       keyword "->"
       exp  <- blockexpr
       return (Guard grd exp)

pguardTest
  = do specialId "otherwise"  -- Haskell help
       fail "hint: use \"_\" instead of \"otherwise\" for the guard condition"
  <|>
    do expr
  <|>
    do wildcard
       return guardTrue
  <?> "guard condition or '_'"


{--------------------------------------------------------------------------
  Op expr
--------------------------------------------------------------------------}
ntlexpr :: LexParser UserExpr -- non-trailing-lambda expression
ntlexpr
  = opexprx False

opexpr
  = opexprx True

opexprx :: Bool -> LexParser UserExpr
opexprx allowTrailingLam
  = do e1 <- prefixexpr allowTrailingLam
       (do ess <- many1 (do { op <- operatorVar; e2 <- prefixexpr allowTrailingLam; return [op,e2]; })
           return (App (Var nameOpExpr True rangeNull)
                    [(Nothing,e) | e <- e1 : concat ess] (combineRanged e1 (concat ess)))
        <|>
          return e1)

etaExpand :: UserExpr -> UserExpr
etaExpand expr =
  let (expr', binders) = etaTransform expr
  in if null binders then expr
     else let -- we sort the binders by position since an expression like `_x.inc._f()` gets
              -- already rewritten to `_f(inc(_x))` by the application parser.
              -- (todo: perhaps we can fix this also by appending the `bs` at the end in the app case below?)
              seqbinders = sortBy (\b1 b2 -> compare (binderNameRange b1) (binderNameRange b2)) binders
              newDef = Lam seqbinders expr' False (getRange expr)
          in -- trace ("eta expanded: " ++ show (ppSyntaxExpr defaultEnv newDef)) $
              newDef

etaTransform :: UserExpr -> (UserExpr, [ValueBinder (Maybe UserType) (Maybe UserExpr)])
etaTransform expr
  = case expr of
      Var name isOp rng | nameIsEtaHole name -> let newName = uniqueRngHiddenName rng "eta"
                                                in (Var newName isOp rng, [ValueBinder newName Nothing Nothing rng rng])
      Ann e tp rng          -> let (e',binders) = etaTransform e in (Ann e' tp rng, binders)
      Parens e name pre rng -> let (e',binders) = etaTransform e in (Parens e' name pre rng, binders)
      App f args rng        -> let (f',bs)     = etaTransform f
                                   (args',bss) = unzip $ map (\(n,e) -> let (e',bs) = etaTransform e in ((n,e'),bs)) args
                               in (App f' args' rng, bs ++ concat bss)
      _ -> (expr,[])

operatorVar
  = do (name,rng) <- qoperator
       return (Var name True rng)
    <|>
    do rng <- keyword ":="
       return (Var nameAssign True rng)


prefixexpr :: Bool -> LexParser UserExpr
prefixexpr allowTrailingLam
  = do ops  <- many prefixOp
       aexp <- appexpr allowTrailingLam
       return (foldr (\op e -> App op [(Nothing,e)] (combineRanged op e)) aexp ops)

appexpr :: Bool -> LexParser UserExpr
appexpr allowTrailingLam
  = do e0 <- atom
       fs <- many (dotexpr <|> applier <|> indexer <|> funapps)
       return $ foldl (\e f -> f e) e0 fs
  where

    dotexpr, indexer, applier, funapps :: LexParser (UserExpr -> UserExpr)
    dotexpr
      = do keyword "."
           (do e <- idcon <|> etaHole
               (do rng0 <- lapp
                   args <- sepBy argument (comma)
                   rng1 <- rparen
                   return (\arg0 -> App e ((Nothing,arg0):args) (combineRanged arg0 rng1))
                <|>
                   return (\arg0 -> App e [(Nothing,arg0)] (combineRanged arg0 e)))
            <|>
              applier
            )

    indexer
      = do rng0 <- lidx
           (do crng <- keyword "ctx"
               ctx  <- ccontext crng
               rng1 <- special "]"
               return (\exp -> let rng = combineRanged exp rng1
                               in App (Var nameCCtxComposeExtend False rng) [(Nothing,exp),(Nothing,ctx)] rng)
            <|>
            do idxs <- sepBy1 expr comma
               rng1 <- special "]"
               return (\exp -> App (Var nameIndex False (combineRange rng0 rng1)) (map (\a -> (Nothing,a)) (exp:idxs)) (combineRange rng0 rng1))
               )

    applier
      = do rng0 <- lapp
           args <- sepBy argument (comma)
           rng1 <- rparen
           return (\exp -> App exp (args) (combineRanged exp rng1))

    funapp | allowTrailingLam = funblock <|> lambda []
           | otherwise        = lambda []

    funapps
      = do fs <- many1 funapp
           return (\arg0 -> injectApply arg0 fs)
      where
        injectApply expr []
          = expr
        injectApply expr fargs
          = case expr of
              App fun args rng ->
                App fun (positional ++ named) rng
                where
                  positional :: [(Maybe (Name, Range), UserExpr)]
                  positional = [(Nothing,a) | (Nothing, a) <- args] ++ nfargs
                  named :: [(Maybe (Name, Range), UserExpr)]
                  named = [(Just n,a) | (Just n,a) <- args]
              _                -> App expr nfargs (combineRanged expr fargs)
          where
            nfargs = [(Nothing,f) | f <- fargs]

argument :: LexParser (Maybe (Name,Range),UserExpr)
argument
  = do exp <- aexpr
       case exp of
         Var name _ rng -> do keyword "="
                              exp2 <- expr
                              case exp2 of
                                Var{} -> return (Just (name,rng),exp2) -- Don't eta expand if the argument is a variable
                                _ -> return (Just (name,rng),etaExpand exp2)
                           <|>
                              return (Nothing,exp)
         _              -> return (Nothing, etaExpand exp)

{--------------------------------------------------------------------------
  Atomic expression
--------------------------------------------------------------------------}
atom :: LexParser UserExpr
atom
  = do idcon
  <|>
    do tupleExpr -- must be second due to '(' operator ')'
  <|>
    do listExpr
  <|>
    do lit <- literal
       return (Lit lit)
  <|>
    do cctxHole
  <|>
    do etaHole
  <|>
    do cctxExpr
  <|>
    do injectExpr
  <?> "(simple) expression"

idcon :: LexParser UserExpr
idcon
  = do (name,rng) <- qidentifier <|> qconstructor
       return $ Var name False rng

literal
  = do (i,rng) <- integer
       return (LitInt i rng)
  <|>
    do (f,rng) <- floatLit
       return (LitFloat f rng)
  <|>
    do (s,rng) <- stringLit
       return (LitString s rng)
  <|>
    do (c,rng) <- charLit
       return (LitChar c rng)
  <?> "constant"


aexpr
  = do e <- expr
       (do keyword ":"
           tp <- ptypescheme
           return (Ann e tp (combineRanged e tp))
        <|>
           return e)



tupleExpr :: LexParser UserExpr
tupleExpr
  = do rng1 <- lparen <?> ""
       es <- sepEndBy aexpr comma
       rng2 <- rparen
       case es of
         []  -> return (Var nameUnit False (combineRange rng1 rng2))
         [e] -> return (Parens e nameNil "" (combineRanged rng1 rng2))
         _   -> return (App (Var (nameTuple (length es)) False (combineRange rng1 rng2)) [(Nothing,e) | e <- es] (combineRange rng1 rng2))


listExpr :: LexParser UserExpr
listExpr
  = do rng1 <- special "[" <?> ""
       es <- sepEndBy aexpr comma
       rng2 <- special "]"
       if null es
        then return (makeNil (combineRange rng1 rng2))
        else return (adjustRange (combineRange rng1 rng2) (foldr (makeCons rng1) (makeNil rng2) (es)))

makeNil rng   = Var nameListNil False rng
makeCons rng x xs = makeApp (Var nameCons False rng) [x,xs]

cctxExpr :: LexParser UserExpr
cctxExpr
  = do rng <- keyword "ctx"
       ccontext rng

ccontext :: Range -> LexParser UserExpr
ccontext rng
  = do ctx <- ntlexpr
       return (makeApp (Var nameCCtxCreate False rng) [ctx])

cctxHole :: LexParser UserExpr
cctxHole
  = do rng <- keyword "hole"
       return (makeApp (Var nameCCtxHoleCreate False rng) [])

etaHole :: LexParser UserExpr
etaHole
  = do { (name,r) <- wildcard; return (Var name False r) }

injectExpr :: LexParser UserExpr
injectExpr
  = do (rng, mkInj) <- injectType
       (do exp <- parens expr <|> funblock      -- need apply or the escape check may fail if it becomes a separate lambda
           return (mkInj exp)
        <|>
        do let name = newHiddenName "mask-action"
           return $ Lam [ValueBinder name Nothing Nothing rng rng] (mkInj (Var name False rng)) False rng)

injectType :: LexParser (Range, UserExpr -> UserExpr)
injectType
 = do rng1 <- keywordInject
      behind <- do { specialId "behind"; return True } <|> return False
      langle
      {-
      tp   <- ptype
      rng2 <- rangle
      return (rng1, \exp -> Inject (promoteType tp) exp behind (combineRanged rng1 rng2))
      -}
      tps1 <- sepBy1 ptype comma
      rng2 <- rangle
      let rng       = combineRange rng1 rng2
          (tp:tps)  = reverse tps1
          base exp  = Inject (promoteType tp) exp behind rng
          mkInj exp = foldl (\e t -> Inject (promoteType t) (Lam [] e False rng) behind rng) (base exp) tps
      return (rng, mkInj)

-----------------------------------------------------------
-- Patterns (and binders)
-----------------------------------------------------------
pbinder :: Range -> LexParser (UserExpr -> ValueBinder () UserExpr)
pbinder preRange
  = do (name,range) <- lqidentifier
       ann <- typeAnnotation
       return (\expr -> ValueBinder name () (ann expr) range (combineRange preRange range))

funid
  = lqidentifier
  -- [] doesn't work with local qualification
  {-
  <|>
    do rng1 <- special "["
       rng2 <- special "]"
       return (nameIndex,combineRange rng1 rng2)
  -}
  {-
  -- secretly allow definition of any name
  <|>
    do (s,rng) <- stringLit
       return (newName s, rng)
  -}

lqidentifier
  = do (name,rng) <- qidentifier
       return (requalifyLocally name, rng)

pattern :: LexParser UserPattern
pattern
  = patAnn

patAnn
  = do p <- patAtom
       maybeTypeAnnot p (\tp0 -> let tp = promoteType tp0
                                 in case p of
                                      PatVar (ValueBinder name Nothing npat rng1 rng2)
                                        -> PatVar (ValueBinder name (Just tp) npat rng1 rng2)
                                      _ -> PatAnn p tp (combineRanged p tp))


patAtom :: LexParser UserPattern
patAtom
  = do (name,rng) <- qconstructor
       (ps,r) <- parensCommasRng namedPattern <|> return ([],rangeNull)
       return (PatCon name ps rng (combineRanged rng r))
  <|>
    do (name,rng) <- lqidentifier
       (do keyword "as"
           p <- pattern
           return (PatVar (ValueBinder name Nothing p rng (combineRanged rng p)))
        <|>
        return (PatVar (ValueBinder name Nothing (PatWild rng) rng rng))
        )
  <|>
    do (_,range) <- wildcard
       return (PatWild range)
  <|>
    do lit <- literal
       return (PatLit lit)
  <|>
    do listPattern
  <|>
    do (ps,rng) <- parensCommasRng namedPattern
       case ps of
         [p] -> return (PatParens (snd p) rng)
         _   -> return (PatCon (nameTuple (length ps)) ps rng rng)

namedPattern :: LexParser (Maybe (Name,Range),UserPattern)
namedPattern
  = do (name,rng) <- try (do { x <- identifier; keyword "="; return x})
       pat <- pattern
       return (Just (name,rng),pat)
  <|>
    do pat <- pattern
       return (Nothing,pat)

maybeTypeAnnot :: a -> (UserType -> a) -> LexParser a
maybeTypeAnnot def f
  = do tp <- typeAnnot
       return (f tp)
  <|>
    return def


-- | `[p1,...,pn]` matches a list of exactly those elements, and `[p1,...,pn,..]` a list that starts with them.
listPattern :: LexParser UserPattern
listPattern
  = do rng1 <- special "[" <?> ""
       (es,open) <- elems
       rng2 <- special "]"
       let tl = case open of
                  Just rng -> PatWild rng
                  Nothing  -> makeNilPat (after rng2)
       if null es
        then return (case open of
                       Just _  -> tl
                       Nothing -> makeNilPat (combineRange rng1 rng2))
        else let pat = (foldr makeConsPat tl es) :: UserPattern
             in return (PatParens pat (combineRange rng1 rng2))
  where
    elems = do rng <- specialOp ".."
               return ([],Just rng)
            <|>
            do p <- pattern
               (do comma
                   (ps,open) <- elems
                   return (p:ps,open))
                <|> return ([p],Nothing)
            <|>
            return ([],Nothing)

makeNilPat :: Range -> UserPattern
makeNilPat rng   = PatCon nameListNil [] rng rng

makeConsPat :: UserPattern -> UserPattern -> UserPattern
makeConsPat x xs = PatCon nameCons [(Nothing,x),(Nothing,xs)] (getRange x) (getRange x)



{--------------------------------------------------------------------------
  Types
--------------------------------------------------------------------------}
typeAnnot :: LexParser UserType
typeAnnot
  = do keyword ":"
       ptype

typeAnnotPar :: LexParser UserType
typeAnnotPar
  = do keyword ":"
       (do rng <- special "?"
           tp <- ptype
           return (TpApp (TpCon nameTpOptional rng) [tp] (combineRanged rng tp))
        <|>
        do rng <- specialOp "$"
           (eff,res) <- tresultTotal -- todo: use proper result
           return (TpApp (TpCon nameTpDelay rng) [eff,res] (combineRanged rng res))
        <|>
        ptype)

ptypescheme :: LexParser UserType
ptypescheme
 = do tp <- pquanSome <|> ptype
      return (promoteType tp)   -- add quantifiers for free type variables
   <?> "type signature"

ptype :: LexParser UserType
ptype
  = pquanForall
  <|>
    pquanSome
  <|>
    do tqual
  <?> "type"


aquantifier
  = do keyword "forall"
       angles tbinders
  <|> return []

squantifier
  = do keyword "some"
       parens tbinders
  <|> return []


pquanSome
  = pquantifier QSome ptype

pquanForall
  = pquantifier QForall tqual

pquanExists
  = pquantifier QExists ptype

pquantifier quan next
  = do rng <- keyword (case quan of QSome -> "some"; QForall -> "forall"; QExists -> "exists")
       params <- angles tbinders
       -- keyword "."
       tp <- next
       let makeQuan = \tname tp -> TpQuan quan tname tp (combineRanged rng tp)
       return (foldr makeQuan tp params)


tqual
  = do tp  <- tarrow
       pqualifier tp

pqualifier tp
  = {-
    do keyword "with"
       ps <- parens (many1 predicate)
       return (TpQual ps tp)
  <|> -}
    return tp

predicate
  = do tp <- tid
       typeApp tp
  <?> "predicate" -- fail "predicates are not allowed for now"

tarrow :: LexParser UserType
tarrow
  = do (tps,rng1) <- tatom
       (do keyword "->"
           (teff,tres) <- tresultTotal
           return (makeTpFun tps teff tres (combineRanged rng1 tres))
        <|>
        return (tuple (tps,rng1)))


teffect
  = do rng1   <- langle
       labels <- sepBy tlabel comma
       (ext,brng)    <- textend
       rng2   <- rangle
       let rng = combineRange rng1 rng2
       return (foldr (makeEffectExtend brng) (ext rng) labels)

textend :: LexParser (Range -> UserType, Range {- "|" -})
textend
  = do brng <- bar
       tp <- teffect <|> tid
       return (const tp,brng)
  <|>
    return (makeEffectEmpty, rangeNull)


tlabel
  = do
       pos <- getPosition
       tp1 <- tid
       case tp1 of
          TpVar name rng -> do
            setPosition pos
            fail $ "encountered effect variable " ++ show name ++ " when an effect label was expected\n  hint: effect variables must be after `|` (e.g. `<labels|e>`), or by themselves (e.g. `e`)"
          _              -> typeApp tp1


tresultTotal :: LexParser (UserType,UserType)
tresultTotal
  = do (mbeff,tres) <- tresult
       let teff = case mbeff of Just tp -> tp
                                Nothing -> makeTpTotal (before (getRange tres))
       return (teff,tres)

tresult :: LexParser (Maybe UserType,UserType)
tresult
  = do (tps1,rng1)  <- tatom
       (teff,tres) <- do (tps,rng) <- tatom
                         return (Just (tuple (tps1,rng)), tuple (tps,rng))
                      <|>
                         return (Nothing {-makeTpTotal (getRange (map snd tps2))-}, tuple (tps1,rng1)) -- TODO: range
       return (teff,tres)
  where
    merge :: [([(Name,UserType)],Range)] -> [(Name,UserType)]
    merge ts  = concat (map fst ts)

tatomic :: LexParser UserType
tatomic
  = do (ts,rng) <- tatom
       return (tuple (ts,rng))

tuple :: ([(Name,UserType)],Range) -> UserType
tuple ([tp],rng) = snd tp
tuple (tps,rng) = TpApp (TpCon (nameTpTuple (length tps)) rng) (map snd tps) rng


tatom :: LexParser ([(Name,UserType)],Range)
tatom
  = {- do tp <- listType
       return (single tp)
  <|>
    -}
    do tp1 <- tid
       tp2 <- typeApp tp1
       return (single tp2)
  <|>
    do rng1 <- special "("
       (do tps  <- sepBy paramTypeX comma
           rng2 <- rparen
           {- case tps of
            []  -> return (single (TpCon nameTpUnit (combineRange rng1 rng2)))
            _   -> -}
           return ([(name,tp) | (name,rng,tp) <- tps], combineRange rng1 rng2)
        <|>
        do cs <- many1 comma
           rng2 <- rparen
           tp <- typeApp (mktuple (length cs + 1) (combineRange rng1 rng2))
           return (single tp)
        )
  <|>
    do tp <- teffect
       return (single tp)
  where
    single tp
      = ([(nameNil,tp)],getRange tp)

    mktuple n rng
      = TpCon (unqualify (nameTuple n)) rng   -- unqualify: means regular lookup

typeApp tp
  = do rng1  <- langle -- liparen
       targs <- sepBy anntypek comma
       rng2  <- rangle
       return (TpApp tp (targs) (combineRanged tp rng2))
  <|>
    do return tp

paramType :: LexParser (Name,Range,UserType)
paramType
  = do (id,rng) <- identifier <|> wildcard <|> return (nameNil, rangeNull)
       keyword ":"
       tp <- parameterType rng
       return (id,rng,tp)

paramTypeX
  = do (id,rng) <- try (do v <- identifier <|> wildcard; keyword ":"; return v)
       tp <- parameterType rng
       return (id,rng,tp)
  <|>
    do tp <- parameterType rangeNull
       return (nameNil,getRange tp,tp)


parameterType rng
  = do rng2 <- special "?"
       tp <- ptype
       return (TpApp (TpCon nameTpOptional rng) [tp] (combineRanged rng2 tp))
    <|>
    do ptype

{-      <|>
        do rng2 <- specialOp "$"
           ([],eff,res) <- tresultTotal -- todo: use proper result
           return (id, rng, TpApp (TpCon nameTpDelay rng) [eff,res] (combineRanged rng2 res))
-}


anntypek
  = do tp <- ptype
       (do specialOp "::"
           kind <- pkind
           return (TpAnn tp kind)
        <|>
           return tp)

tid
  = do (id,rng) <- qvarid <|> typeidCtx
       return (if isTypeVar id then TpVar id rng else TpCon id rng)
  <|>
    do (id,rng) <- wildcard <?> ""
       return (TpVar id rng)

listType
  = do rng1 <- special "["
       ( do tp   <- ptype
            rng2 <- special "]"
            return (TpApp (TpCon nameTpList rng1) [tp] (combineRange rng1 rng2))
        <|>
         do rng2 <- special "]"
            return (TpCon nameTpList (combineRange rng1 rng2))
        )


-- Just before or after a token.
before range
  = makeRange (rangeStart range) (rangeStart range)

after range
  = makeRange (rangeEnd range) (rangeEnd range)


makeTpFun args effect res
  = -- TpApp (TpApp (makeTpApp (TpCon (nameTpFun (length args)) (combineRanged args res)) args) effect) res
    TpFun args effect res


makeTpApp tp args
  = TpApp tp args

makeApp expr args
  = App expr [(Nothing,a) | a <- args] (combineRanged expr args)

makeTpPure rng
  = TpCon nameTpPure rng

makeTpTotal rng
  = TpCon nameEffectEmpty rng

makeEffectEmpty rng
  = TpCon nameEffectEmpty rng

makeEffectExtend rng (label) ext
  = TpApp (TpCon nameEffectExtend rng) [label,ext] (combineRanged (getRange label) ext)

{--------------------------------------------------------------------------
  Type binder
--------------------------------------------------------------------------}
tbinderDef :: LexParser (UserKind -> TypeBinder UserKind)
tbinderDef
  = do (id,rng) <- tbinderId
       return (\kind -> TypeBinder id kind rng rng)

tbinderId
  = typeid
  -- <|> tlist <|> ttuple
  --  <|> toptional <|> tdelay
  -- <|> temptyOrExtend
  -- secretly allow definition of any name
  {-
  <|>
    do (s,rng) <- stringLit
       return (newName s, rng)
  -}
{-
tlist
  = do rng1 <- special "["
       rng2 <- special "]"
       return (unqualify nameTpList,combineRange rng1 rng2)  -- unqualify: local lookup?

ttuple
  = do rng1 <- lparen
       cs   <- many (comma)
       rng2 <- rparen
       return (unqualify (nameTpTuple (length cs+1)), combineRange rng1 rng2) -- unqualify: local lookup?


temptyOrExtend
  = do rng1 <- langle
       (do bar <?> "extend bar"
           rng2 <- rangle
           return (nameEffectExtend, combineRange rng1 rng2)
        <|>
        do rng2 <- rangle
           return (nameEffectEmpty, combineRange rng1 rng2))
-}

tbinders :: LexParser [TypeBinder UserKind]
tbinders
  = sepBy tbinder (comma)

tbinder :: LexParser (TypeBinder UserKind)
tbinder
  = do (id,rng) <- varid <?> "type parameter"
       kind     <- kindAnnot
       return (TypeBinder id kind rng rng)

kindAnnot :: LexParser UserKind
kindAnnot
  = do specialOp "::"
       kind <- pkind
       return kind
  <|>
    return KindNone



{--------------------------------------------------------------------------
  Kinds
--------------------------------------------------------------------------}
pkind :: LexParser UserKind
pkind
  = do params <- parensCommas pkind
       keyword "->"
       res    <- pkind
       return (foldr KindArrow res params)
  <|>
    do k <- katom
       (do keyword "->"
           res <- pkind
           return (KindArrow k res)
        <|>
        return k)
  <?> "kind"

katom
  = do parensx lparen KindParens pkind
  <|>
    do rng <- specialConId "V"
       return (KindCon nameKindStar rng)
  <|>
    do rng <- specialConId "X"
       return (KindCon nameKindLabel rng)
  <|>
    do rng <- specialConId "E"
       return (KindCon nameKindEffect rng)
  <|>
    do rng <- specialConId "H"
       return (KindCon nameKindHeap rng)
  <|>
    do rng <- specialConId "S"
       return (KindCon nameKindScope rng)
  <|>
    do rng <- specialConId "HX"
       return (makeKindHandled rng) -- (KindCon nameKindHandled rng)
  {- <|>
    do rng <- specialConId "HX1"
       return (makeKindHandled rng) -- (KindCon nameKindHandled1 rng)
  -}
  <?> "kind constant (V,E,H,S,X,or HX)"

makeKindHandled rng
  = KindArrow (KindCon nameKindEffect rng) (KindArrow (KindCon nameKindStar rng) (KindCon nameKindStar rng))

-----------------------------------------------------------
-- Braces and parenthesis
-----------------------------------------------------------
semiBraces :: LexParser a -> LexParser [a]
semiBraces p
  = do (xs,rng) <- semiBracesRanged p
       return xs

semiBracesRanged :: LexParser a -> LexParser ([a],Range)
semiBracesRanged p
  = do rng1 <- lcurly
       many semiColon
       xs <- sepEndBy p semiColons1
       rng2 <- rcurly
       return (xs,combineRange rng1 rng2)

semiBracesRanged1 :: LexParser a -> LexParser ([a],Range)
semiBracesRanged1 p
  = do rng1 <- lcurly
       many semiColon
       xs <- sepEndBy1 p semiColons1
       rng2 <- rcurly
       return (xs,combineRange rng1 rng2)

semiBraced :: LexParser a -> LexParser a
semiBraced p
  = do rng1 <- lcurly
       many semiColon
       x <- p
       many semiColon
       rng2 <- rcurly
       return x

semis p
  = sepEndBy p semiColons1

semiColons1
  = many1 semiColon

anglesRanged p
  = bracketed langle rangle (,) p


anglesCommas p
  = angles (sepBy p comma)

angles p
  = bracketed langle rangle const p

parensCommas p
  = parensx lparen const (sepBy p comma)

parensRng p
  = parensx lparen (,) p

parens p
  = parensx lparen const p

parensCommasRng p
  = parensx lparen (,) (sepBy p comma)

parensx lpar f p
  = bracketed lpar rparen f p

curlies p
  = curliesx const p

curliesx f p
  = bracketed lcurly rcurly f p

bracketed open close f p
  = do rng1 <- open
       x <- p
       rng2 <- close
       return (f x (combineRanged rng1 rng2))


-----------------------------------------------------------
-- Lexical tokens
-----------------------------------------------------------
lapp     = lparen      -- special "(.apply" <?> show "("
lidx     = special "[" -- special "[.index" <?> show "["
lparen   = special "(" -- <|> liparen
rparen   = special ")"
langle   = specialOp "<"
rangle   = specialOp ">"

--lcurly   = special "{" <|>
--rcurly   = special "}"

bar      = keyword "|" -- specialOp "|"
comma    = special ","


{-
liparen :: LexParser Range
liparen
  = do (Lexeme rng _) <- parseLex LexLIParen
       return rng
-}

semiColon :: LexParser Range
semiColon
  = do (Lexeme rng _) <- parseLex LexInsSemi <|> parseLex (LexSpecial ";")
       return rng
  <?> show ";"

lcurly :: LexParser Range
lcurly
  = do (Lexeme rng _) <- parseLex LexInsLCurly <|> parseLex (LexSpecial "{")
       return rng
  <?> show "{"

rcurly :: LexParser Range
rcurly
  = do (Lexeme rng _) <- parseLex LexInsRCurly <|> parseLex (LexSpecial "}")
       return rng
  <?> show "}"


-----------------------------------------------------------
-- Identifiers & Operators
-----------------------------------------------------------

identifier
  = ensureUnqualified "identifier" qidentifier

qidentifier :: LexParser (Name,Range)
qidentifier
  = qvarid <|> qidop

qconstructor :: LexParser (Name,Range)
qconstructor
  = qconid

qoperator :: LexParser (Name,Range)
qoperator
  = qop
  {-
  <|>
    do rng1 <- special "`"
       (name,rng) <- (qidentifier <|> qconstructor)
       rng2 <- special "`"
       return (name,rng {- combineRange rng1 rng2 -})
  -}

-----------------------------------------------------------
-- Unqualified Identifiers
-----------------------------------------------------------
varid :: LexParser (Name,Range)
varid
  = ensureUnqualified "identifier" qvarid

idop :: LexParser (Name,Range)
idop
  = ensureUnqualified "operator" qidop

conid :: LexParser (Name,Range)
conid
  = ensureUnqualified "constructor" qconid
  {-
  -- secretly allow any name
  <|>
    do (s,rng) <- stringLit
       return (newName s,rng)
  -}

op :: LexParser (Name,Range)
op = ensureUnqualified "operator" qop

typeid ::  LexParser (Name,Range)
typeid
  = do (name,rng) <- qtypeid
       if (isQualified name)
        then fail ("qualified type variable: " ++ show (name,rng))
        else return (name,rng)
  {-
  -- secretly allow definition of any name
  <|>
    do (s,rng) <- stringLit
       return (newName s, rng)
  -}

ensureUnqualified :: String -> LexParser (Name,a) -> LexParser (Name,a)
ensureUnqualified entity p
  = do (name,x) <- p
       if (isQualified name)
        then fail ("qualified " ++ entity)
        else return (name,x)


-----------------------------------------------------------
-- Lexical tokens
-----------------------------------------------------------
qtypeid, typeidCtx :: LexParser (Name,Range)
qtypeid
  = try $
    do pos <- getPosition
       (name,range) <- qvarid <|> typeidCtx
       if (not (isTypeVar name))
        then return (name,range)
        else -- trace ("not a qtype: " ++ show name) $
             do setPosition pos
                mzero <?> "type name (and not type variable)"

typeidCtx
  = do r <- keyword "ctx"
       return (newName "ctx",r)

qop :: LexParser (Name,Range)
qop
  = do (Lexeme rng (LexOp id)) <- parseLex (LexOp nameNil)
       return (id,rng)
  <?> "operator"

prefixOp :: LexParser UserExpr
prefixOp
  = do (Lexeme rng (LexPrefix id)) <- parseLex (LexPrefix nameNil)
       return (Var id True rng)
  <?> ""

-- is really qvarid, varid, from the spec
qvarid :: LexParser (Name,Range)
qvarid
  = do (Lexeme rng (LexId id)) <- parseLex (LexId nameNil)
       return (id,rng)
  <?> "identifier"

-- is really qidop and idop from the spec
qidop :: LexParser (Name,Range)
qidop
  = do (Lexeme rng (LexIdOp id)) <- parseLex (LexIdOp nameNil)
       return (id,rng)
  <?> ""

-- is really qconid and conid in the spec
qconid :: LexParser (Name,Range)
qconid
  = do (Lexeme rng (LexCons id doc)) <- parseLex (LexCons nameNil "")
       return (id,rng)
  <?> "constructor"

modulepath :: LexParser (Name,Range)
modulepath
  = do (id,rng) <- qvarid
       return (nameAsModuleName id, rng) -- return the entire module path as one identifier
  <?> "module path"

wildcard :: LexParser (Name,Range)
wildcard
  = do (Lexeme rng (LexWildCard id)) <- parseLex (LexWildCard nameNil)
       if (showPlain id == "_")
        then let p = rangeStart rng
             in return (uniqueRngName rng "_w", rng)
        else return (id,rng)
  <?> "wildcard"


integer :: LexParser (Integer,Range)
integer
  = do (Lexeme rng (LexInt i _)) <- parseLex (LexInt 0 "0")
       return (i,rng)
  <?> "integer"

floatLit :: LexParser (Double,Range)
floatLit
  = do (Lexeme rng (LexFloat f _)) <- parseLex (LexFloat 0.0 "0.0")
       return (f,rng)
  <?> "float"

charLit :: LexParser (Char,Range)
charLit
  = do (Lexeme rng (LexChar c)) <- parseLex (LexChar ' ')
       return (c,rng)
  <?> "character"

stringLit :: LexParser (String,Range)
stringLit
  = do (Lexeme rng (LexString s)) <- parseLex (LexString "")
       return (s,rng)
  <?> "string"


specialOp :: String -> LexParser Range
specialOp s
  = try (
      do (Lexeme rng (LexOp op)) <- parseLex (LexOp nameNil)
         if (showPlain op == s)
          then return rng
          else fail s
      <?> show s
    )

specialId :: String -> LexParser Range
specialId s
  = try (
      do (Lexeme rng (LexId id)) <- parseLex (LexId nameNil)
         if (showPlain id == s)
          then return rng
          else fail s
      <?> show s
    )

specialConId :: String -> LexParser Range
specialConId s
  = try (
      do (Lexeme rng (LexCons id _)) <- parseLex (LexCons nameNil "")
         if (showPlain id == s)
          then return rng
          else fail s
      <?> show s
    )



special :: String -> LexParser Range
special s
  = do (Lexeme rng _) <- parseLex (LexSpecial s)
       return rng
  <?> show s


specialIdOr :: String -> [String] -> LexParser Range
specialIdOr kw [] = specialId kw
specialIdOr kw deprecated
  = choice (specialId kw : map deprecate deprecated)
  where
    deprecate  k = do rng <- specialId k
                      warnDeprecated k kw rng
                      return rng


keywordOr :: String -> [String] -> LexParser Range
keywordOr kw [] = keyword kw
keywordOr kw deprecated
  = choice (keyword kw : map deprecate deprecated)
  where
    deprecate  k = do rng <- keyword k
                      warnDeprecated k kw rng
                      return rng

dockeywordOr :: String -> [String] -> LexParser (Range,String)
dockeywordOr kw [] = dockeyword kw
dockeywordOr kw deprecated
  = choice (dockeyword kw : map deprecate deprecated)
  where
    deprecate k  = do x <- dockeyword k
                      warnDeprecated k kw (fst x)
                      return x


keyword :: String -> LexParser Range
keyword s
  = do (Lexeme rng _) <- parseLex (LexKeyword s "")
       return rng
  <?> show (LexKeyword s "")

dockeyword :: String -> LexParser (Range,String)
dockeyword s
  = do (Lexeme rng (LexKeyword _ doc)) <- parseLex (LexKeyword s "")
       return (rng,doc)
  <?> show s

docconid :: LexParser (Name,(Range,String))
docconid
  = -- ensureUnqualified "constructor" $
    (do (Lexeme rng (LexCons id doc)) <- parseLex (LexCons nameNil "")
        return (requalifyLocally id,(rng,doc))
     <?> "constructor")


warnDeprecated dep new rng
  = do pos <- getPosition
       pwarning ("warning " ++ show pos ++ ": keyword \"" ++ dep ++ "\" is deprecated. Consider using \"" ++ new ++ "\" instead.") rng


pwarningMessage msg rng
  = do pos <- getPosition
       pwarning ("warning " ++ show pos ++ ": " ++ msg) rng

pwarning :: String -> Range -> LexParser ()
pwarning msg rng = modifyState (\prev -> prev{ pwarnings = (pwarnings prev) ++ [(msg, rng)] } )

getTargetPlatform :: LexParser TargetPlatform
getTargetPlatform 
  = do s <- getState
       return (ptargetPlatform s)

uniqueRngHiddenName :: Range -> String -> Name
uniqueRngHiddenName rng prefix =
  let pos  = rangeStart rng
      uniq = show (posLine pos) ++ "_" ++ show (posColumn pos)
  in newHiddenNameEx prefix uniq

uniqueRngName :: Range -> String -> Name
uniqueRngName rng prefix =
  let pos  = rangeStart rng
      uniq = "-l" ++ show (posLine pos) ++ "-c" ++ show (posColumn pos)
  in newName (prefix ++ uniq)



{--------------------------------------------------------------------------
  Adjust the range of an expression
--------------------------------------------------------------------------}
adjustRange :: Range -> UserExpr -> UserExpr
adjustRange rng expr
  = Parens expr nameNil "" rng


adjustTpRange :: Range -> UserType -> UserType
adjustTpRange rng tp
  = TpParens tp rng
