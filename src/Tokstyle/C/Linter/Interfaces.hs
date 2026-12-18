{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms   #-}
{-# LANGUAGE Strict            #-}
{-# LANGUAGE ViewPatterns      #-}
module Tokstyle.C.Linter.Interfaces (descr) where

import           Control.Monad                   (forM, forM_)
import           Data.Functor.Const              (Const (..))
import           Data.List                       (sortOn)
import qualified Data.Map.Strict                 as Map
import           Data.Maybe                      (catMaybes, listToMaybe)
import qualified Data.Set                        as Set
import           Data.Text                       (Text)
import qualified Data.Text                       as Text
import           Language.C.Analysis.AstAnalysis (ExprSide (..), tExpr)
import           Language.C.Analysis.DefTable    (lookupTag)
import           Language.C.Analysis.SemRep      (CompType (..),
                                                  CompTypeRef (..), FunDef (..),
                                                  GlobalDecls (..),
                                                  IdentDecl (..),
                                                  MemberDecl (..),
                                                  ParamDecl (..), TagDef (..),
                                                  Type (..), TypeName (..),
                                                  VarDecl (..), VarName (..))
import           Language.C.Analysis.TravMonad   (Trav, catchTravError,
                                                  getDefTable)
import           Language.C.Analysis.TypeUtils   (canonicalType)
import           Language.C.Data.Ident           (SUERef (..), identToString)
import           Language.C.Data.Node            (NodeInfo, posOfNode)
import qualified Language.C.Pretty               as C
import           Language.C.Syntax.AST           (CExpr, CExpression (..))
import           Prettyprinter                   (Doc, pretty, (<+>))
import           Tokstyle.C.Env                  (Env, recordLinterError)
import           Tokstyle.C.Patterns             (pattern FunPtrParams,
                                                  pattern TY_void_ptr)
import           Tokstyle.C.TraverseAst          (AstActions (..), astActions,
                                                  traverseAst)
import           Tokstyle.C.TravUtils            (backticks)


-- | Table and object of a call through a table of functions.
data Holder
    = Fields SUERef String String
    -- ^ Struct type, table field and object field.
    | Vars String String String
    -- ^ Function name, table variable and object variable.
    deriving (Eq, Ord, Show)

-- | The holder without its object. Every call through the same table has to
-- pass the same object.
tableOf :: Holder -> Holder
tableOf = \case
    Fields s t _ -> Fields s t ""
    Vars f t _   -> Vars f t ""

-- | A call through a table of functions.
data Call = Call
    { callTable  :: SUERef
    -- ^ The struct type of the table.
    , callHolder :: Maybe Holder
    -- ^ Nothing if the object comes from somewhere else.
    , callParam  :: Maybe String
    -- ^ The name of the called function's object parameter.
    , callAt     :: NodeInfo
    }


-- | Get the calls in a function body.
callsIn :: IdentDecl -> [CExpr]
callsIn = getConst . traverseAst astActions
    { doExpr = \e act -> Const [ e | CCall{} <- [e] ] *> act }


typeOf :: CExpr -> Trav Env (Maybe Type)
typeOf e = catchTravError (Just <$> tExpr [] RValue e) (const (return Nothing))


-- | Get the struct type a value of this type is, or points to.
structOf :: Bool -> Type -> Maybe SUERef
structOf arrow ty = case (arrow, canonicalType ty) of
    (True, PtrType (canonicalType -> DirectType (TyComp (CompTypeRef ref _ _)) _ _) _ _) -> Just ref
    (False, DirectType (TyComp (CompTypeRef ref _ _)) _ _) -> Just ref
    _ -> Nothing


membersOf :: SUERef -> Trav Env (Maybe [MemberDecl])
membersOf ref = do
    defs <- getDefTable
    return $ case lookupTag ref defs of
        Just (Right (CompDef (CompType _ _ members _ _))) -> Just members
        _                                                 -> Nothing


memberName :: MemberDecl -> Maybe String
memberName = \case
    MemberDecl (VarDecl (VarName i _) _ _) _ _ -> Just (identToString i)
    _                                          -> Nothing


-- | Check whether a struct's fields are all pointers to functions.
isTable :: [MemberDecl] -> Bool
isTable members = not (null members) && all isFunPtr members
  where
    isFunPtr (MemberDecl (VarDecl _ _ (FunPtrParams _)) _ _) = True
    isFunPtr _                                               = False


-- | Get the name of a function's first parameter if that is a `void *`.
objectParam :: Type -> Maybe String
objectParam = \case
    FunPtrParams (ParamDecl (VarDecl (VarName i _) _ (canonicalType -> TY_void_ptr)) _ : _) -> Just (identToString i)
    _ -> Nothing


structName :: SUERef -> String
structName = \case
    NamedRef i -> identToString i
    ref        -> show (C.pretty ref)


observe :: String -> CExpr -> Trav Env (Maybe Call)
observe fn = \case
    CCall fun@(CMember tbl _ arrow _) args ni -> do
        tableTy <- typeOf tbl
        case structOf arrow =<< tableTy of
            Nothing -> return Nothing
            Just table -> membersOf table >>= \case
                Just members | isTable members -> (objectParam =<<) <$> typeOf fun >>= \case
                    -- Skip calls to functions without an object parameter.
                    Nothing -> return Nothing
                    param -> do
                        holder <- holderOf fn tbl (listToMaybe args)
                        return $ Just $ Call table holder param ni
                _ -> return Nothing
    _ -> return Nothing


holderOf :: String -> CExpr -> Maybe CExpr -> Trav Env (Maybe Holder)
holderOf fn tbl obj = case (tbl, obj) of
    (CMember base t arrow _, Just (CMember base' o arrow' _))
        | arrow == arrow', show (C.pretty base) == show (C.pretty base') -> do
            baseTy <- typeOf base
            return $ do
                s <- structOf arrow =<< baseTy
                return $ Fields s (identToString t) (identToString o)
    (CVar t _, Just (CVar o _)) -> return $ Just $ Vars fn (identToString t) (identToString o)
    _ -> return Nothing


-- | Report the first call of each holder.
check :: Holder -> Call -> Trav Env ()
check holder call = case holder of
    Fields s t o -> do
        names <- fmap (map memberName) <$> membersOf s
        if fmap Set.fromList names == Just (Set.fromList [Just t, Just o]) && fmap length names == Just 2
            then case callParam call of
                Just p | p /= o -> recordLinterError (callAt call) $
                    code o <+> "is the object of" <+> code (structName s) <> "'s functions, which call it"
                    <+> code p <> ": give the field the same name"
                _ -> return ()
            else recordLinterError (callAt call) $
                code t <+> "and" <+> code o <+> "are a table of functions and the object it takes,"
                <+> "kept as separate fields of" <+> code (structName s) <> ": put them in a struct of their own"
    Vars _ t o -> recordLinterError (callAt call) $
        code t <+> "and" <+> code o <+> "are a table of functions and the object it takes,"
        <+> "passed separately: pass them as one struct holding both"
  where
    code :: String -> Doc a
    code = backticks . pretty


analyse :: GlobalDecls -> Trav Env ()
analyse decls = do
    calls <- fmap concat . forM (Map.elems (gObjs decls)) $ \case
        d@(FunctionDef (FunDef (VarDecl (VarName i _) _ _) _ _)) ->
            catMaybes <$> mapM (observe (identToString i)) (callsIn d)
        _ -> return []
    let byTable = Map.fromListWith (flip (++)) [ (callTable c, [c]) | c <- calls ]
    forM_ (Map.elems byTable) $ \cs -> case mapM callHolder cs of
        -- Skip a table if any call through it passes some other object.
        Just holders | all ((== 1) . Set.size) (objects holders) -> do
            let firsts = Map.fromListWith (\_ old -> old)
                    [ (h, c) | (h, c) <- sortOn (posOfNode . callAt . snd) (zip holders cs) ]
            mapM_ (uncurry check) (Map.toList firsts)
        _ -> return ()
  where
    objects holders = Map.elems $ Map.fromListWith Set.union [ (tableOf h, Set.singleton h) | h <- holders ]


descr :: (GlobalDecls -> Trav Env (), (Text, Text))
descr = (analyse, ("interfaces", Text.unlines
    [ "Checks that function tables are stored with the object they take."
    , ""
    , "A table of functions is a struct with only function pointers in it. If all"
    , "calls through a table pass the same object first, the two make an interface."
    , "An interface is a struct with two fields for the table and the object:"
    , "`struct Foo { const Foo_Funcs *funcs; void *self; };`. The object field has"
    , "the same name as the first parameter of the functions."
    , ""
    , "**Reason:** code can't pass a table with the wrong object. All interfaces"
    , "look the same."
    ]))
