package femtoml

object AST

//a program is a list of statements
sealed trait Program
case object EmptyStmt extends Program
case class SeqStmt(head: Statement, tail: Program) extends Program 

//a statement is an expression or a declaration
sealed trait Statement

sealed trait Expr extends Statement

/*
expr:
	- Num number                          | 5067
	- Character char                      | c
	- Constructor string [expr]           | <"s", [e1, ..., eN]>
	- Identifier string                   | val
	- Apply expr expr                     | e1 e2
	- Fun identifier expr                 | \ i . e
	- CaseFun [(expr, expr)]              | \ ( p1 -> b1 | ... | pN -> bN)
	- Let decl expr                       | let d in e 
*/

case class Num(value: Long) extends Expr
case class Character(value: Char) extends Expr
case class Constructor(string: String, args: List[Expr]) extends Expr
case class Identifier(id: String) extends Expr
case class Apply(expr1: Expr, expr2: Expr) extends Expr
case class Fun(arg: String, body: Expr) extends Expr
case class CaseFun(cases: List[(Expr, Expr)]) extends Expr
case class Let(decl: Decl, expr: Expr) extends Expr

case class Match(arg: Expr, cases: List[(Expr, Expr)]) extends Expr


sealed trait TypeExpr
/*
type_expr:
	- NumType                             | Num
	- CharType                            | Char
	- VarType                             | a
	- ConstructorType [type_exprs]        | Constructor [t1, ..., tN]
	- FunType type_expr type_expr         | t1 -> t2
	- PolyType [identifier] type_expr     | @ i1, ..., iN. t
*/

case object NumType extends TypeExpr                                                     { override def toString: String = "Num" }
case object CharType extends TypeExpr                                                    { override def toString: String = "Char" }
case class VarType(id: String) extends TypeExpr                                          { override def toString: String = id }
case class ConstructorType(id: String, argTypes: List[TypeExpr]) extends TypeExpr        { override def toString: String = 
																							if (argTypes.isEmpty) id else s"$id[${argTypes.mkString(", ")}]"  }
case class FunType(argType: TypeExpr, returnType: TypeExpr) extends TypeExpr             { override def toString: String = s"($argType) -> ($returnType)" }

case class PolyType(vars: List[String], body: TypeExpr) extends TypeExpr                 { override def toString: String = 
																							if (vars.isEmpty) body.toString else s"@${vars.mkString(", ")}. $body" }
		
case class UnknownType(var texpr: Option[TypeExpr]) extends TypeExpr                     { override def toString: String = texpr match { case None => "Unknown"
																															             case Some(t) => t.toString } }
class RigidType(var id: String = "") extends TypeExpr                                    { override def toString: String = if (id == "") then "RigidType" else id }


sealed trait Decl extends Statement
/*
decl:
	- ValDec identifier expr              | i = e 
	- AndDec decl decl                    | d1 and d2
	- SeqDec decl decl                    | d1 ; d2
	- RecDec decl                         | rec d
	- HasType identifier type_expr        | i : e
*/
case class ValDec(id: String, value: Expr) extends Decl
case class AndDec(dec1: Decl, dec2: Decl) extends Decl
case class SeqDec(dec1: Decl, dec2: Decl) extends Decl
case class RecDec(decl: ValDec) extends Decl
case class DataDec(id: String, vars: List[String], constructors: List[(String, List[TypeExpr])]) extends Decl
case class HasType(id: String, typeExpr: TypeExpr) extends Decl


