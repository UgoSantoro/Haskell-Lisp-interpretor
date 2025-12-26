module Data where
import Lib

type Symb = (String, Exp)



data Value = Null
            | Number Int
            | Symbol String
            | Boolean Bool deriving (Show)


toString :: Value -> String
toString Null = ""
toString (Number val) = show val
toString (Symbol val) = val
toString (Boolean val)
    | val = "#t"
    | otherwise = "#f"

getValInt :: Value -> Int
getValInt (Symbol val) = 0
getValInt (Boolean val) = 0
getValInt (Number val) = val
getValInt _ = 0

getInt :: Exp -> Int
getInt (Node val) = 0
getInt (Val val) = getValInt val
getInt _ = 0

getValString :: Value -> String
getValString (Symbol val) = val
getValString (Number val) = ""
getValString (Boolean val) = ""
getValString _ = ""

getString :: Exp -> String
getString (Node val) = ""
getString (Val val) = getValString val
getString _ = ""

valType :: Value -> String
valType (Symbol val) = "Symbol"
valType (Number val) = "Number"
valType (Boolean val) = "Boolean"
valType _ = "Null"

data Exp = Val Value | Node [Exp] deriving (Show)

toStringExp :: Exp -> String
toStringExp (Val expr) = toString expr

toStringExp (Node []) = "()"
toStringExp (Node lst) = "(" ++ unwords (map toStringExp lst) ++ ")"

toStringCons :: Exp -> String
toStringCons (Node lst) = "(" ++ (toStringExp (lst !! 0)) ++ " . " ++ (toStringExp (lst !! 1)) ++ ")"

{-class GetExp a where
    getExp :: Exp -> Maybe a

instance GetExp Value where
    getExp (Val i) = Just i
    getExp       _ = Nothing

instance GetExp [Exp] where
    getExp (Node b) = Just b
    getExp        _ = Nothing-}


{-data Expr = Null
                | Number Double
                | Boolean Bool
                | Variable String
                | Pair Expr Expr
                | Exception String
                | Lambda [Expr] Expr
                | PrimitiveProcedure ([Expr] -> Expr)
                | Application Expr [Expr]
                | Definition Expr Expr
                | If Expr Expr Expr
                | Cond [(Expr, Expr)]-}
