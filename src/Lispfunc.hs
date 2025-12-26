module Lispfunc where
import Data

quote :: [Exp] -> Exp
quote [] = Node []
quote expr = head expr

{-primitives = [
	("quote", quote),
	("cons", createPair),
	("car", pairFirst),
	("cdr", createList),
	("list", makeLambda),
	("lambda", evalExpr),
	("let", isEqual),
	("eq?", numberEquals),
	("atom?", booleanEquals),
	("cond?", variableEquals),
	("+", addNumbers),
	("-", subtractNumbers),
	("*", multiplyNumbers),
	("<", numberLessThan),
	("div", numberLessThan),
	("mod", numberLessThan)]-}
