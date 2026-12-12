module AST
  ( Line(..)
  , formatAt
  , sanitizeDisplay
  , AutoKind(..)
  , MoveDir(..)
  , Program
  , Decl(..)
  , StateDecl(..)
  , TransDecl(..)
  , CFGRuleDecl(..)
  , LitDecl(..)
  , AssertKind(..)
  , Expr(..)
  , exprLine
  , exprLabel
  ) where

import Data.Char (isControl)

data Line = SourcePos
  { sourcePath :: FilePath
  , sourceRow :: !Int
  , sourceColumn :: !Int
  , sourceText :: String
  } deriving (Eq)

-- Keep AST/token dumps and execution logs compact.
instance Show Line where
  show = show . sourceRow

-- | Replace terminal-control, line-break and bidi-override characters with
-- '?' so a string (e.g. a file path) is safe to print inside diagnostics.
sanitizeDisplay :: String -> String
sanitizeDisplay = map printable

-- Block terminal controls, line breaks and bidi overrides, not script joiners.
printable :: Char -> Char
printable c
  | isControl c || c `elem` "\x061c\x200e\x200f" = '?'
  | c >= '\x2028' && c <= '\x202e' = '?'
  | c >= '\x2066' && c <= '\x2069' = '?'
  | otherwise = c

formatAt :: Line -> String -> String
formatAt (SourcePos path row col text) msg =
  sanitizeDisplay path ++ ":" ++ show row ++ ":" ++ show editorCol ++ ": " ++ sanitizeDisplay msg
  ++ "\n  " ++ map excerpt text ++ "\n  " ++ map pad prefix ++ "^"
  where
    -- VS Code columns count UTF-16 units; lexer offsets index Haskell Chars.
    prefix = take (col - 1) text
    editorCol = col + length (filter (> '\xffff') prefix)
    excerpt '\t' = '\t'
    excerpt c = printable c
    pad '\t' = '\t'
    pad _    = ' '

data AutoKind = KDFA | KNFA | KMealy | KPDA | KTM
  deriving (Eq, Show)

data MoveDir = MLeft | MRight | MStay
  deriving (Eq, Show)

type Program = [Decl]

data AssertKind
  = AEquiv Expr Expr
  | AEmpty Expr
  | ANonEmpty Expr
  | ASubset Expr Expr
  | AInfinite Expr
  | AAccepts Expr String (Maybe Int)
  | ARejects Expr String (Maybe Int)
  deriving (Eq, Show)

data Decl
  = DImport   Line FilePath
  | DAlphabet Line (Maybe String) [Char]
  | DMachine  Line AutoKind String (Maybe String) (Maybe String) [StateDecl]
  | DCFG      Line String (Maybe String) [CFGRuleDecl]
  | DPCP      Line String [(String, String)]
  | DSAT      Line String [[LitDecl]]
  | DLet      Line String Expr
  | DTest     Line Expr String (Maybe String) (Maybe Int)
  | DRun      Line Expr String (Maybe Int)
  | DAssert   Line AssertKind
  | DDraw     Line Expr (Maybe String)
  | DTrace    Line Expr String (Maybe FilePath) (Maybe Int)
  | DToRegex  Line Expr
  | DSolve    Line String (Maybe Int)
  | DReduce   Line String String (Maybe String)
  | DProfile  Line Expr [String] (Maybe Int)
  deriving (Eq, Show)

data StateDecl = StateDecl
  { sdLine   :: Line
  , sdStart  :: Bool
  , sdAccept :: Bool
  , sdReject :: Bool
  , sdName   :: String
  , sdTrans  :: [TransDecl]
  } deriving (Eq, Show)

data TransDecl = TransDecl
  { tdLine    :: Line
  , tdSym     :: Maybe Char     -- Input/Read symbol (Nothing = eps for NFA/PDA)
  , tdPop     :: Maybe String   -- PDA pop symbol (Nothing = eps)
  , tdOut     :: Maybe String   -- Mealy output / PDA push / TM write
  , tdDir     :: Maybe MoveDir  -- TM head direction
  , tdTargets :: [String]
  } deriving (Eq, Show)

data CFGRuleDecl = CFGRuleDecl
  { crLine :: Line
  , crLhs  :: String
  , crAlts :: [[String]]        -- [] means epsilon production
  } deriving (Eq, Show)

data LitDecl
  = LPos String
  | LNeg String
  deriving (Eq, Show)

data Expr
  = EVar         Line String
  | ERegex       Line (Maybe String) String
  | EDeterminize Line Expr
  | EMinimize    Line Expr
  | ECNF         Line Expr
  | EToPDA       Line Expr
  | EComplement  Line Expr
  | EStar        Line Expr
  | EConcat      Line Expr Expr
  | EIntersect   Line Expr Expr
  | EUnion       Line Expr Expr
  | ECompose     Line Expr Expr
  deriving (Eq, Show)

exprLine :: Expr -> Line
exprLine (EVar l _)         = l
exprLine (ERegex l _ _)     = l
exprLine (EDeterminize l _) = l
exprLine (EMinimize l _)    = l
exprLine (ECNF l _)         = l
exprLine (EToPDA l _)       = l
exprLine (EComplement l _)  = l
exprLine (EStar l _)        = l
exprLine (EConcat l _ _)    = l
exprLine (EIntersect l _ _) = l
exprLine (EUnion l _ _)     = l
exprLine (ECompose l _ _)   = l

exprLabel :: Expr -> String
exprLabel (EVar _ n)         = n
exprLabel (ERegex _ _ pat)   = "regex(" ++ show pat ++ ")"
exprLabel (EDeterminize _ e) = "determinize(" ++ exprLabel e ++ ")"
exprLabel (EMinimize _ e)    = "minimize(" ++ exprLabel e ++ ")"
exprLabel (ECNF _ e)         = "cnf(" ++ exprLabel e ++ ")"
exprLabel (EToPDA _ e)       = "to_pda(" ++ exprLabel e ++ ")"
exprLabel (EComplement _ e)  = "!" ++ exprLabel e
exprLabel (EStar _ e)        = "(" ++ exprLabel e ++ ")*"
exprLabel (EConcat _ a b)    = "(" ++ exprLabel a ++ " . " ++ exprLabel b ++ ")"
exprLabel (EIntersect _ a b) = "(" ++ exprLabel a ++ " & " ++ exprLabel b ++ ")"
exprLabel (EUnion _ a b)     = "(" ++ exprLabel a ++ " | " ++ exprLabel b ++ ")"
exprLabel (ECompose _ a b)   = "(" ++ exprLabel a ++ " >> " ++ exprLabel b ++ ")"
