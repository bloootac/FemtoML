//point of contact for type.scala, datatype.scala, infer.scala
package femtoml

import femtoml.DataType
import femtoml.Type
import femtoml.AST


object TypeChecker

// helper functions for creating + printing type contexts
def emptyTypeContext = TypeContext(Map.empty, Map.empty, Map.empty)

def mapDifference[A,B,C](m1: Map[A,B], m2: Map[A,B], cont: Map[A,B] => C) : C = cont((m1.toSet -- m2.toSet).toMap)

def contextDifference[A](c1: TypeContext, c2: TypeContext, cont: TypeContext => A) : A = {
	mapDifference(c1.variables, c2.variables, vs =>
		mapDifference(c1.constructors, c2.constructors, cs =>
			mapDifference(c1.typeDefs, c2.typeDefs, ts => 
				cont(TypeContext(vs, cs, ts)))))
}

def runTypeChecker[A](p: Program, env: TypeContext, cont: TypeContext => A) : A = {
	
	// check user-defined datatypes 
	checkDataTypes(p, {case (defenv, conenv) => 
	
	// augment environment with user-defined datatypes and constructors 
		val env2 = TypeContext(env.variables, env.constructors ++ conenv, env.typeDefs ++ defenv)
	
	// type the program in this environment
		typeProgram(p, env2, cont)})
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
