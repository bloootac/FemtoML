package femtoml 

import femtoml.AST

object SSA

/* ============================================================ */

case class SSAException(message: String) extends Exception(message)

// set of used variable names
val usedNames = scala.collection.mutable.Set[String]()

type VarNames = Map[String, String]

/* ============================================================ */

// convert a FemtoML AST into SSA-form
def programToSSA[A](program: Program, varNames : VarNames, cont: Program => A) : A = {

	program match
		case EmptyStmt    => cont(EmptyStmt)
		case SeqStmt(h,t) => 
			h match	
				// convert the expression to SSA-form, then convert the rest of the program
				case e : Expr => exprToSSA(e, varNames, newExpr => 
									programToSSA(t, varNames, newTail => 
										cont(SeqStmt(newExpr, newTail))))
				
				// convert the declaration to SSA-form, then convert the rest of the program with the new context
				case d : Decl => declToSSA(d, varNames, (newDecl, newVarNames) =>
									programToSSA(t, newVarNames, newTail =>
										cont(SeqStmt(newDecl, newTail))))
}

// convert a declaration into SSA-form
def declToSSA[A](decl: Decl, varNames: VarNames, cont: (Decl, VarNames) => A) : A = {
	decl match
		case ValDec(id, expr)          => 
			// create a new unique identifier
			freshVarName(id, usedNames, newId =>
				// convert the expression to SSA-form
				exprToSSA(expr, varNames, newExpr =>
					// construct the new declaration and the new variable mapping
					cont(ValDec(newId, newExpr), varNames + (id -> newId))))
					
		case AndDec(d1, d2)            =>
			/* an example:
				x = 0; (x = 9 and y = x);; should be converted to 
				x_0 = 0; (x_1 = 9 and y_0 = x_0);;
			*/
			
			// convert the first declaration in the original context
			declToSSA(d1, varNames, (nd1, vs1) =>
				// convert the second declaration, disregarding the new variable name mapping
				declToSSA(d2, varNames, (nd2, vs2) =>
					// construct a new AndDec, with the variable name mappings of d2 overwriting those of v1
					cont(AndDec(nd1, nd2), vs1++vs2)))
					
		case SeqDec(d1, d2)            =>
			// convert the first declaration with the original context
			declToSSA(d1, varNames, (nd1, vs1) =>
				// convert the second declaration with the new context 
				declToSSA(d2, vs1, (nd2, vs2) => 
					// return a SeqDec with the resulting context
					cont(SeqDec(nd1, nd2), vs2)))
		
		case RecDec(ValDec(id, expr))  => 
			// create a fresh identifier and add it to the environment before converting the expression to SSA-form
			freshVarName(id, usedNames, newId =>
				val newVarNames = varNames + (id -> newId)
				exprToSSA(expr, newVarNames, newExpr =>
					cont(RecDec(ValDec(newId, newExpr)), newVarNames)))
			
		// datatype and type declarations do not need to change
		case other                     => cont(other, varNames)
}

// convert an expression to SSA-form
def exprToSSA[A](expr: Expr, varNames: VarNames, cont: Expr => A) : A = {
	expr match
		// convert each constructor argument to SSA-form 
		case Constructor(id, args)     => exprListToSSA(args, varNames, newArgs => cont(Constructor(id, newArgs)))
		
		// replace an identifier from the original program with its corresponding current identifier 
		case Identifier(id)            => 
			val newId = varNames.getOrElse(id, throw new SSAException(s"Undeclared variable $id"))
			cont(Identifier(newId))
			
		// create a unique identifier for the argument, then convert the function body into SSA-form with the augmented context
		case Fun(arg, body)            => 
			freshVarName(arg, usedNames, newArg => 
				exprToSSA(body, varNames + (arg -> newArg), newBody => 
					cont(Fun(newArg, newBody))))
		
		// convert each case to SSA 
		case CaseFun(cases)            => casesToSSA(cases, varNames, newCases => cont(CaseFun(newCases)))
		
		// convert the declaration to SSA-form, then convert the expression to SSA-form with the newly-introduced mapping
		case Let(d, e)                 => 
		
			declToSSA(d, varNames, (newDecl, newVarNames) =>
				exprToSSA(e, newVarNames, newExpr =>
					cont(Let(newDecl, newExpr))))
			
		// characters and numbers do not need to change
		case other                     => cont(other)
}

// convert a list of expressions to SSA-form 
def exprListToSSA[A](exprs: List[Expr], varNames: VarNames, cont: List[Expr] => A) : A = {
	exprs match
		case e::es => exprToSSA(e, varNames, newExpr => 
						exprListToSSA(es, varNames, newExprs =>
							cont(newExpr::newExprs)))
		case Nil   => cont(Nil)
}

/* ============================================================ */

// convert a case pattern to SSA-form, keeping track of all new bindings
def patternToSSA[A](pattern: Expr, varNames: VarNames, cont: (Expr, VarNames) => A) : A = {
	pattern match
		// replace any identifiers in the original pattern with a unique identifier 
		case Identifier(id)             => freshVarName(id, usedNames, newId => cont(Identifier(newId), varNames + (id -> newId)))
		// convert each argument in a constructor pattern to SSA
		case Constructor(id, args)      => patternListToSSA(args, varNames, (newArgs, newVarNames) => cont(Constructor(id, newArgs), newVarNames))
		// numbers and characters do not need to change
		case other                      => cont(other, varNames)
}

// convert a list of case patterns to SSA-form
def patternListToSSA[A](patterns: List[Expr], varNames: VarNames, cont: (List[Expr], VarNames) => A) : A = {
	patterns match
		case p::ps => patternToSSA(p, varNames, (newPat, vs1) =>
						patternListToSSA(ps, varNames, (newPats, vs2) =>
							cont(newPat::newPats, vs1 ++ vs2)))
		case Nil   => cont(Nil, Map.empty)
}

// convert a list of cases to SSA-form 
def casesToSSA[A](cases: List[(Expr, Expr)], varNames: VarNames, cont: List[(Expr, Expr)] => A) : A = {
	cases match
		case (pat, body)::cs => 
			// convert the pattern to SSA-form and store new context 
			patternToSSA(pat, varNames, (newPat, newVarNames) =>
				// convert the body to SSA-form with the new context
				exprToSSA(body, newVarNames, newBody =>
					// convert the rest of the cases to SSA-form and continue
					casesToSSA(cs, varNames, newCases => 
						cont((newPat, newBody)::newCases))))
		case Nil             => cont(Nil)
}

/* ============================================================ */

// generate a unique identifier with a given prefix
def freshVarName[A](prefix: String, usedNames: scala.collection.mutable.Set[String], cont: String => A) : A = {
	var idNum = 0
	var newName = s"${prefix}_${idNum}"
	
	while(usedNames.contains(newName))
		idNum+=1
		newName = s"${prefix}_${idNum}"
	
	usedNames+=newName
	cont(newName)
}

// given a list of prefixes, generate a list of unique identifiers with the corresponding prefixes
def freshVarNameList[A](prefixes: List[String], usedNames: scala.collection.mutable.Set[String], cont: List[String] => A) : A = {
	prefixes match
		case p::ps => freshVarName(p, usedNames, newP => freshVarNameList(ps, usedNames, newPs => cont(newP::newPs)))
		case Nil   => cont(Nil)
}





