//point of contact for type.scala, datatype.scala, infer.scala
package femtoml

import femtoml.DataType
import femtoml.Type
import femtoml.AST


object TypeChecker

// main program
def runTypeChecker[A](p: Program, env: TypeContext, cont: (TypeContext, Program) => A) : A = {
	
	// check user-defined datatypes 
	checkDataTypes(p, {case (defenv, conenv) => 
	    // augment environment with user-defined datatypes and constructors 
		val env2 = TypeContext(env.variables, env.constructors ++ conenv, env.typeDefs ++ defenv)
		// perform a pass of the program to correctly parse constructors that were mistaken for functions/variables
		constructorPass(p, env2.constructors.keys.toList, p2 => 
			// type the program; return the type context and the modified program
			typeProgram(p2, env2, tenv => cont(tenv, p2)))})
}

// helper functions for creating + printing type contexts
def emptyTypeContext = TypeContext(Map.empty, Map.empty, Map.empty)

def mapDifference[A,B,C](m1: Map[A,B], m2: Map[A,B], cont: Map[A,B] => C) : C = cont((m1.toSet -- m2.toSet).toMap)

def contextDifference[A](c1: TypeContext, c2: TypeContext, cont: TypeContext => A) : A = {
	mapDifference(c1.variables, c2.variables, vs =>
		mapDifference(c1.constructors, c2.constructors, cs =>
			mapDifference(c1.typeDefs, c2.typeDefs, ts => 
				cont(TypeContext(vs, cs, ts)))))
}

def printTypeEnv[A](env: TypeContext, prevEnv: TypeContext, cont: () => A) : A = {
	
	contextDifference(env, prevEnv,
		_ match
			case TypeContext(vars, constructors, typeDefs) =>
				for ((k, v) <- vars) println(s"$k : $v")
				for ((k, v) <- constructors) println(s"$k : $v")
				for ((k, v) <- typeDefs) println(s"$k : $v")
				cont()
	)
}


/*
	when the program is parsed, constructors are indistinguishable from function applications and variables.
	here, we construct a pass of the given AST and return a modified AST with correctly parsed constructors
*/
def constructorPass[A](p: Program, constructors: List[String], cont: Program => A) : A = {
	p match
		case SeqStmt(a, b) => 
			constructorPass(b, constructors, b2 =>
				a match 
					case e : Expr => constructorPassExpr(e, constructors, e2 => cont(SeqStmt(e2, b2)))
					case d : Decl => constructorPassDecl(d, constructors, d2 => cont(SeqStmt(d2, b2)))
			)
		case EmptyStmt     => cont(p)
}

// given an expression, return a modified expression with correctly parsed constructors
def constructorPassExpr[A](expr: Expr, constructors: List[String], cont: Expr => A) : A = {
	expr match
		// a constructor was incorrectly parsed as a variable; convert it to the correct type
		case Identifier(id) if constructors.contains(id) => cont(Constructor(id, Nil))
		
		// perform a check on all of the constructor's arguments, and return the modified constructor
		// (I don't think this case ever comes to pass, but it's here just in case)
		case Constructor(id, args)                       => constructorPassArgs(args, constructors, xs => cont(Constructor(id, xs)))
		
		// a function application in the AST might actually be a constructor application
		case Apply(f, x)                                 => 
			constructorPassExpr(x, constructors, x2 => 
				constructorPassExpr(f, constructors, f2 => f2 match
					case Constructor(id, args) => cont(Constructor(id, args :+ x2))
					case _                     => cont(Apply(f2, x2))))
					
		// perform the check on all components of these expression types 
		case Fun(arg, body)                              => constructorPassExpr(body, constructors, body2 => cont(Fun(arg, body2)))
		case CaseFun(cases)                              => constructorPassCases(cases, constructors, cases2 => cont(CaseFun(cases2)))
		case Let(decl, expr)                             => 
			constructorPassDecl(decl, constructors, decl2 =>
				constructorPassExpr(expr, constructors, expr2 =>
					cont(Let(decl2, expr2))))
					
		case _                                           => cont(expr)
}

// given a declaration, return a modified declaration with correctly parsed constrcutors
def constructorPassDecl[A](decl: Decl, constructors: List[String], cont: Decl => A) : A = {
	decl match
		case ValDec(id, expr)                            => constructorPassExpr(expr, constructors, expr2 => cont(ValDec(id, expr2)))
		case AndDec(d1, d2)                              => constructorPassDecl(d1, constructors, r1 =>
																constructorPassDecl(d2, constructors, r2 => 
																	cont(AndDec(r1, r2))))
		case SeqDec(d1, d2)                              => constructorPassDecl(d1, constructors, r1 =>
																constructorPassDecl(d2, constructors, r2 => 
																	cont(SeqDec(r1, r2))))
		case RecDec(ValDec(id, expr))                    => constructorPassExpr(expr, constructors, expr2 => cont(RecDec(ValDec(id, expr2))))
		case _                                           => cont(decl)
}

// helper function for performing the constructor pass on a list of expressions
def constructorPassArgs[A](args: List[Expr], constructors: List[String], cont: List[Expr] => A) : A = {
	args match
		case x::xs => constructorPassExpr(x, constructors, x2 => 
						constructorPassArgs(xs, constructors, xs2 =>
							cont(x2::xs2)))
		case Nil   => cont(Nil)
}

// helper function for performing the constructor pass on a list of cases 
def constructorPassCases[A](cases: List[(Expr, Expr)], constructors: List[String], cont: List[(Expr, Expr)] => A) : A = {
	cases match
		case (patt, expr)::cs => 
			constructorPassExpr(patt, constructors, patt2 =>
				constructorPassExpr(expr, constructors, expr2 =>
					constructorPassCases(cs, constructors, cs2 => cont((patt2, expr2)::cs2))))
		case Nil             => cont(Nil)							
		
}

