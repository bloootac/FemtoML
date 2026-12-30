package femtoml

import femtoml.AST

import scala.collection.mutable.Set

object LambdaLifter

/*
TODO:
	- lazy lambda lifting 
	- floating out lets & letrecs
	
*/

/* ============================================================ */

type VarLevels = Map[String, Int]

case class MFE(name: String, exprTree: ExprTree)

sealed trait ExprTree {
	def level: Int
}
	
case class LeafExpr(expr: Expr, level: Int) extends ExprTree
case class ApplyTree(f: ExprTree, x: ExprTree, level: Int) extends ExprTree
case class ConstructorTree(id: String, args: List[ExprTree], level: Int) extends ExprTree
case class LetTree(decl: DeclTree, body: ExprTree, level: Int) extends ExprTree

sealed trait DeclTree

case class ValDecTree(id: String, value: ExprTree) extends DeclTree
case class AndDecTree(dt1: DeclTree, dt2: DeclTree) extends DeclTree
case class SeqDecTree(dt1: DeclTree, dt2: DeclTree) extends DeclTree
case class RecDecTree(dtl: ValDecTree) extends DeclTree


case class SuperComb(id: String, args: List[String], body: Expr)
case class LiftedProgram(combDefs: List[SuperComb], program: List[Expr])
case class LifterException(message: String) extends Exception(message)

/* ============================================================ */

// set of variable/SC names that have already been used
val usedNames = Set[String]()

/* map from global variable name in original program to its current name in the lifted program
  used to deal with "overwritten" variables, e.g.
  
  x = 10
  y = x::[]
  x = 5
  z = x::[]
  
*/
val varNames = Map[String, String]()

// list of combinator definitions
val combDefs = scala.collection.mutable.List[SuperComb]()
/* ============================================================ */

/* transform a FemtoML AST into a list of supercombinator definitions along with a list of expressions to evaluate
	this follows the fully-lazy lambda lifting algorithm as described in chapter 15 of "The Implememtation of Functional Programming Languages"
	
	pdf to book: https://simon.peytonjones.org/assets/pdfs/slpj-book-1987-searchable.pdf
*/
def liftProgram[A](program: Program, varLevels: VarLevels, cont: LiftedProgram => A) : A = {

	val exprList = scala.collection.mutable.List[Expr]()

	program match
		case EmptyStmt    => cont(LiftedProgram(combDefs, exprList))
		case SeqStmt(h,t) => {
			h match
				// lift expression and add to expr list 
				case e : Expr => liftExpr(e, 0, varLevels, et => 
									treeToExpr(et, e => 
										exprList+=e
										liftProgram(t)))
					
				// lift declaration
				case d : Decl => liftDecl(d, varLevels, () => liftProgram(t))

		}
}

// lambda-lift an expression
def liftExpr[A](expr: Expr, depth: Int, varLevels: VarLevels, cont: ExprTree => A) : A = {

	expr match
		// numbers and characters have level 0
		case Num(_)                => cont(LeafExpr(expr, 0))
		case Character(_)          => cont(LeafExpr(expr, 0))
		
		case Identifier(id)        => 
			// check if it's a local variable 
			varLevels.get(id) match
				case Some(level) => cont(LeafExpr(Identifier(id), level))
				case None        =>
					// check if it's a global variable
					varNames.get(id) match
						case Some(scId) => cont(LeafExpr(Identifier(scId), 0))
						case None       => throw LifterException(s"Undeclared variable $id")

		// list all arguments of a constructor before creating the tree 
		case Constructor(id, args) => liftExprList(args, depth, varLevels, argts =>
										createConstructorTree(id, argts, cont))
			
		// lift an application's function, then lift its argument, then create the lifted tree
		case Apply(f, x)           =>
			liftExpr(f, depth, varLevels, ft =>
				liftExpr(x, depth, varLevels, xt =>
					createApplyTree(ft, xt, cont)))
					
		
		case Fun(arg, body)        =>
			val newDepth = depth + 1
				
			// lift function body with augmented context
			liftExpr(body, newDepth, varLevels + (arg -> newDepth), bt =>
				// detect the MFEs in the lifted tree and replace their occurrences in the tree with unique identifiers
				// from this, we get the new expression and the list of MFEs
				abstractMFEs(bt, newDepth, case (e, mfes) =>
					// construct a new supercombinator for each MFE with the appropriate list of arguments
					finishAbstraction(arg, e, mfes, cont)))
					
					
		case CaseFun(cases)         =>
				val newDepth = depth + 1
				
				// lift all the cases, returning a list of (pattern, lifted expr) tuples
				liftCases(cases, newDepth, varLevels, cts =>
					// abstract away all the MFEs in every lifted case body, returning the new bodies and all the MFEs
					abstractMFEList(cts.map(_._2), newDepth, case (bs, mfes) =>
						// create a list of (pattern, lifted + abstracted expr) tuples
						val newCases = cts.map(_._1).zip(bs)
						
						// create a fresh name for the argument that the case function will take
						freshName("CaseArg", arg =>
							// create a Match instance that takes this argument and applies the case function to it
							// we do this to remove the function abstraction from the CaseFun
							val body = Match(Identifier(arg), newCases)
							// create a supercombinator for all the MFEs of this Match instance
							finishAbstraction(arg, body, mfes, cont))))
					
			case Let(decl, expr)     =>
			
				// let statements at the global level can floated out 
				if (depth == 0)
					// store original state of varNames
					var originalNames = varNames.toMap
					
					// lift the declaration to the global level
					liftDecl(decl, varLevels, () =>
						// lift the expression
						liftExpr(expr, depth, varLevels, et =>
							// restore varNames to original state and continue
							varNames.clear()
							varNames++=originalNames
							
							cont(et)))
				
				else
					// lift local declaration to get tree and additional bindings 
					liftLocalDecl(decl, depth, varLevels, (dt, vs) =>
						// lift the expression in the context of these additional bindings
						liftExpr(expr, depth, varLevels ++ vs, et =>
							// generate a LetTree with this information
							cont(LetTree(dt, et, depth))))
					
			
}

/* ============================================================ */

// lift a global definition
def liftDecl[A](decl: Decl, varLevels: VarLevels, cont: () => A) : A = {

	decl match
	
		// create a zero-argument SC from a declaration
		ValDec(id, expr)                => 
			liftExpr(expr, 0, varLevels, et =>
				treeToExpr(et, e =>
					freshName(s"GLOB_$id", newId =>
						varNames.update(id, newId)
					
						combDefs += SuperComb(newId, Nil, e)
						cont()))
					
		
		AndDec(d1, d2)                  => 
		
			// store the current state of varNames before lifting the first declaration
			val originalNames = varNames.toMap
			
			liftDecl(d1, varLevels, () =>
				
				// get the new bindings that were introduced by lifting d1
				val bindings1 = varNames.filter{ case(id, sc) => originalNames.get(id) != Some(sc) }
				
				// reset varNames to its original state before lifting d2
				varNames.clear()
				varNames ++= originalNames
				
				liftDecl(d2, varLevels, () =>
					// get the new bindings that were introduces by lifting d2
					val bindings2 = varNames.filter{ case(id, sc) => originalNames.get(id) != Some(sc) }
					
					// combine the environments 
					varNames.clear()
					varNames++= originalNames
					varNames++= bindings1
					varNames++= bindings2 
					
					cont()))
			
		// lift d1, then lift d2
		SeqDec(d1, d2)                  => liftDecl(d1, varLevels, () => liftDecl(d2, varLevels, cont))
		RecDec(ValDec(id, expr))        => 
		
			// make a new identifier and add it to varNames, since the expr will reference it 
			freshName(s"$GLOB_$id", newId => 
				varNames.update(id, newId)
				
				// lift the expr and create a zero-argument SC 
				liftExpr(expr, 0, varLevels, et =>
					treeToExpr(et, e =>
						combDefs += SuperComb(newId, Nil, e)
						cont())))
				
		// ignore data and type declarations
		DataDec(_, _, _)                => cont()
		HasType(_, _)                   => cont()
		
	
}

// lift a local declaration, returning the declaration tree and a map of the new bindings introduced by the declaration
def liftLocalDecl[A](decl: Decl, depth: Int, varLevels: VarLevels, cont: (DeclTree, VarLevels) => A) : A = {
	decl match
		case ValDec(id, expr)            => liftExpr(expr, depth, varLevels, et => cont(ValDecTree(id, et), Map(id -> depth)))
			
		case AndDec(d1, d2)              => 
			liftLocalDecl(d1, depth, varLevels, case (dt1, vs1) =>
				liftLocalDecl(d2, depth, varLevels, case (dt2, vs2) =>
					cont(AndDecTree(dt1, dt2), vs1++vs2)))
					
		case SeqDec(d1, d2)              => 
			liftLocalDecl(d1, depth, varLevels, case (dt1, vs1) => 
				liftLocalDecl(d2, depth, varLevels ++ vs1, case (dt2, vs2) => 
					cont(SeqDecTree(dt1, dt2), vs1++vs2))) 
					
		case RecDec(ValDec(id, expr))    => 
			val varLevel = Map(id -> depth)
			
			liftExpr(expr, depth, varLevels++varLevel, et =>
				cont(RecDecTree(ValDecTree(id, et)), bindings)
				
		case DataDec(_, _, _)            => cont(LeafDecl(decl), Map.empty)
		case HasType(_, _)               => cont(LeafDecl(decl), Map.empty)
		
}

/* ============================================================ */

// given a function tree and an argument tree, create an application node 
def createApplyTree[A](ft: ExprTree, xt: ExprTree, cont: ExprTree => A) : A = {
	val maxDepth = scala.math.max(ft.level, xt.level)					
	cont(ApplyTree(ft, xt, maxDepth))
}

// given an identifier and a set of argument expression trees, create a constructor tree node 
def createConstructorTree[A](id: String, argts: List[ExprTree], cont: ExprTree => A) : A = {

	var maxArgDepth = 0
	if (argts.length > 0) maxArgDepth = argts.map(_.level).max
				
	cont(ConstructorTree(id, argts, level))
}

/* ============================================================ */

// convert an ExprTree to an Expr
def treeToExpr[A](tree: ExprTree, cont: Expr => A) : A = {
    tree match 
        case LeafExpr(e, _)                => cont(e)
        case ApplyTree(ft, xt, _)          => treeToExpr(ft, f => treeToExpr(xt, x => cont(Apply(f, x))))
        case ConstructorTree(id, argts, _) => treeListToExprs(argts, args => cont(Constructor(id, args)))
        case LetTree(dect, exprt, _)       => declTreeToDecl
    
}

// convert a list of ExprTrees to a list of Exprs
def treeListToExprs[A](trees: List[ExprTree], cont: List[Expr] => A) : A = {
	trees match
		case t::ts => treeToExpr(t, e => treeListToExprs(ts, es => cont(e::es)))
		case Nil   => cont(Nil)
}

// convert a DeclTree to a Decl
def treeToDecl[A](tree: DeclTree, cont: Decl => A) : A = {
	tree match
		case ValDecTree(id, et, _)              => treeToExpr(et, e => cont(ValDec(id, e)))
		case SeqDecTree(dt1, dt2, _)            => treeToDecl(dt1, d1 => treeToDecl(dt2, d2 => cont(SeqDec(d1, d2))))
		case AndDecTree(dt1, dt2, _)            => treeToDecl(dt1, d1 => treeToDecl(dt2, d2 => cont(AndDec(d1, d2))))
		case RecDecTree(dt)                     => treeToDecl(dt, d => cont(RecDec(d)))
}

/* ============================================================ */

/* given a lifted expr:
	- descend its tree to identify all its MFEs
	- give a new identifier to each MFE and replace its occurrence in the tree with that identifier as we go along
	- return the modified expr and a list of its MFEs
*/
def abstractMFEs[A](tree: ExprTree, depth: Int, cont: (Expr, List[MFE]) => A) : A = {
	tree match
		// leaf values and nullary constructors aren't MFEs
		case LeafExpr(e, 0)                     => cont(e, Nil)
		case ConstructorTree(id, Nil, _)        => cont(Constructor(id, Nil), Nil)
		
		case LetTree(dt, et, _) =>
			abstractDeclMFEs(dt, depth, case (d, dMFEs) =>
				abstractMFEs(et, depth, case (e, eMFEs) =>
					cont(Let(d, e), dMFEs ++ eMFEs)))
		
		// as soon as we hit a node with level < depth, we've found an MFE
		case t if t.level < depth               => 
			
			/* if this is a maximal constant expression, we directly turn it into a supercombinator of zero arguments
			   and use the name of the supercombinator instead of the expression
			   (optimisation from chap. 15)
			*/
			if (t.level == 0)
				treeToExpr(t, e => 
					constructSC(Nil, e, sc => 
						cont(Identifier(sc), Nil)))
				
			// otherwise, this is a normal MFE - give it a fresh identifier, replace the expression tree with that identifier, and return the MFE in the list 		
			else 
				freshName("MFE", name =>
					cont(Identifier(name), List(MFE(name, t)))
		
		/* leaf value with level >= depth
			nothing more to explore from here, and no MFEs
		*/		
        case LeafExpr(e, _) => cont(e, Nil)
        
        // application node with level >= depth: explore both child nodes for MFEs
		case ApplyTree(ft, xt, _)               =>
			abstractMFEs(ft, depth, case (f, fMFEs) =>
				abstractMFEs(xt, depth, case (x, xMFEs) =>
					cont(Apply(f, x), fMFEs ++ xMFEs)
		// constructor node with level >= depth: explore all argument nodes for MFEs 
		case ConstructorTree(id, argts, _)       => 
			abstractMFEList(argts, depth, case (args, mfes) =>
				cont(Constructor(id, args), mfes))
								
}

// given a lifted declaration, search for all of its subexpressions and abstract away all MFEs from them
def abstractDeclMFEs[A](tree: DeclTree, depth: Int, cont: (Decl, List[MFE]) => A) : A = {
	tree match
		case ValDecTree(id, et)       => abstractMFEs(et, depth, case (e, mfes) => cont(ValDec(id, e), mfes))
		case SeqDecTree(dt1, dt2)     => abstractDeclMFEs(dt1, depth, case (d1, mfes1) =>
											abstractDeclMFEs(dt2, depth, case (d2, mfes2) =>
												cont(SeqDec(d1, d2), mfes1 ++ mfes2)))
		case AndDecTree(dt1, dt2)     => abstractDeclMFEs(dt1, depth, case (d1, mfes1) =>
											abstractDeclMFEs(dt2, depth, case (d2, mfes2) =>
												cont(AndDec(d1, d2), mfes1 ++ mfes2)))
		case RecDecTree(dt)           => abstractDeclMFEs(dt, depth, case (d, mfes) => cont(RecDec(d), mfes))
		case LeafDecl(d)              => cont(d, Nil)
		
}

// call abstractMFEs for each expression tree in a list and return the aggregated results
def abstractMFEList[A](trees: List[ExprTree], depth: Int, cont: (List[Expr], List[MFE]) => A) : A = {
	trees match
		case t::ts => abstractMFEs(t, depth, case (e, m) =>
						abstractMFEList(ts, depth, case (es, ms) =>
							cont(e::es, m++ms)))
		case Nil   => cont(Nil, Nil)
}

/* ============================================================ */

// lift every expression in a list 
def liftExprList[A](exprs: List[Expr], depth: Int, varLevels: VarLevels, cont: List[ExprTree] => A) : A = {
	exprs match
		case e::es => liftExpr(e, depth, varLevels, et =>
						liftExprList(es, depth, varLevels, ets =>
							cont(et::ets)))
		case Nil   => cont(Nil)
}

/* ============================================================ */

/* input: a list of argument names, a lifted function body, and a list of MFEs from that body
	construct the supercombinator definition with this information
	and return an expression tree of the SC applied to its arguments
*/
def finishAbstraction[A](arg: String, body: Expr, mfes: List[MFE], cont: ExprTree => A) : A = {
	// the function will take MFEs in increasing order of depth - makes room for optimisation described in chapter 15
    val sortedMFEs = mfes.sortBy(_.exprTree.level)
    val args = sortedMFEs.map(_.name) :+ arg
    // construct list of expressions that will be passed to the SC as arguments 
    val argTrees = sortedMFEs.map(_.exprTree)
	// construct the SC definition with the list of argument names,
	// then construct the tree of the SC applied to its arguments
    constructSC(args, body, id => constructSCApplication(id, argTrees, cont))
}

// construct a supercombinator definition 
def constructSC[A](args: List[String], expr: Expr, cont: String => A) : A = {
	// create a unique id for the supercombinator
	freshName("SC", id =>
		// add it to combDefs and continue with the new id
		combDefs += SuperComb(id, args, expr)
		cont(id))
} 

// given a SC's id and list of expressions to pass as arguments, construct the expression tree of the SC applied to each argument in order
def constructSCApplication[A](scId: string, args: List[ExprTree], cont: ExprTree => A) : A = {
	applyArgsToTree(LeafExpr(Identifier(scId), 0), args, cont)
}

// helper function to create SC application tree 
def applyArgsToTree[A](currentTree: TreeExpr, args: List[ExprTree], cont: ExprTree => A = {
	args match
		case a::as => 
			createApplyTree(currentTree, a, t =>
				applyArgsToTree(t, as, cont))
			
			
		case Nil   => cont(currentTree)
}

/* ============================================================ */

// given a pattern, collect a list of all its bound variables
def collectPatternVars[A](pattern: Expr, cont: List[String] => A) : A = {
	pattern match 
		case Identifier(id)       => cont(List(id))
		case Constructor(_, args) => collectPatternListVars(args, cont)
		case _                    => cont(Nil)
}

// given a list of patterns, collect a list of all their bound variables
def collectPatternListVars[A](patterns: List[Expr], cont: List[String] => A) : A = {
	patterns match
		case p::ps => collectPatternVars(p, vs1 => collectPatternListVars(ps, vs2 => cont(vs1 ++ vs2)))
		case Nil   => cont(Nil)
}

// given a list of cases, generate a list of all the cases with lifted bodies 
def liftCases[A](cases: List[(Expr, Expr)], depth: Int, varLevels: VarLevels, cont: List[(Expr, ExprTree)] => A) : A = {
	cases match
		case (pat, body)::cs =>
			// collect the bound variables in the pattern and assign the given depth to them 
			collectPatternVars(pat, vs =>
				val newVarLevels = varLevels ++ vs.map(v => v -> depth)
				// lift the case body in the context of this augmented environment
				liftExpr(body, depth, newVarLevels, bt =>
					// lift the rest of the cases and collect the results
					liftCases(cs, depth, varLevels, cts => cont((pat, bt)::cts))))
		case Nil             => cont(Nil)
}

/* ============================================================ */

// given a prefix, generate a unique identifier string
def freshName[A](prefix: String, cont: String => A) : A = {
	var nextId = 0
	var newName = s"${prefix}_${nextId}"
	
	while (usedNames.contains(newName)) 
		nextId+=1
		newName = s"${prefix}_${nextId}"
		
	usedNames+=newName
	cont(newName)
	
} 

/* ============================================================ */







