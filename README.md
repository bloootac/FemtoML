# FemtoML [WIP] 

FemtoML is intended to be a "minimal" subset of [PicoML](https://github.com/sufrin/PicoML).

FemtoML *expressions* with examples:
- numbers: `7`
- characters: `'x'`
- constructors of the form `<id, [arg1, ..., argN]>`:
	- `<Nil, []>`
	- `<Cons, [7, <Nil, []>] >`
- functions of the form `\x.b`:
	- `\x.0`
	- `\x.\y.x`
- case functions of the form `\(pat1 -> body1 | ... | patN -> bodyN)`:
	- `\(<Cons, [x, xs]> -> 0 | <Nil, []> -> 1)`
- function applications `f x`
	- `(\x.x) 0`

FemtoML *declarations*:
- value declarations: `id = expr`
- sequential declarations: `decl1 ; decl2`
- simultaneous declarations: `decl1 and decl2`
- recursive declarations: `rec id = expr`
- declaration with type annotations: `x : typeexpr; x = ...`
- datatype declarations: `data Id <typevars> = ConsDec1 | ... | ConsDecN` where
	- `typevars` is a list of type variables that the constructor takes
	- each `ConsDec` is of the form `ConsId <typelist>` where `typelist` describes the types of each of the constructor's arguments
	- examples:
		- `data Tree a = Leaf | Node (Tree a) (Tree a)`
		- `data X = A Int | B Char | C`
		
FemtoML *type expressions*:
- primitives: `Num`, `Char`
- function type: `a -> b`
- polymorphic type: `@ a1, ..., aN . body`
- constructor type: `Id t1 ... tN`

This project currently contains a type-checker and interpreter for the language.


## Prerequisites
- [Scala](https://www.scala-lang.org/download/) version 3.9.0 or above 
- [ScalaLR](https://github.com/sufrin/ScalaLR) for parser generation


## Building the parser
ScalaLR is used to generate the parser files. See `femtoml-parser.scalalr` for the reduction rules. These files are already included in this project under `generated/`, but you can re-generate them using this command:  
`PATH_TO_SCALALR/Assets/scalalr femtoml-parser.scalalr`

Compile the parser files:  
`scalac   -classpath PATH_TO_SCALALR/Assets/scalalrruntime.jar   -d .   AST.scala   FemtoMLScanner.scala   generated/components/*.scala`




## Interpreter 

TODO: write build and run scripts for interpreter

Building the interpreter:
```sh
scalac   -classpath ../ScalaLR/Assets/scalalrruntime.jar   -d .   AST.scala   FemtoMLScanner.scala   generated/components/*.scala   datatype.scala infer.scala typeannotations.scala type.scala typechecker.scala semantics.scala femtoml.scala
```
Running the interpreter: 
```sh
scala run --classpath ".:../ScalaLR/Assets/scalalrruntime.jar" --main-class FemtoML
```

Example use:
```sh
femtoml> data List a = Nil | Cons a (List a);;
Nil : [] -> List[a]
Cons : [a, List[a]] -> List[a]
List : List[a]

femtoml> map : @x,y. (Num -> y) -> (List x) -> (List y); rec map = \f . \( <Nil, []> -> <Nil, []> | <Cons, [x, xs]> -> <Cons, [(f x), (map f xs)]> );;
ERROR: femtoml.TypeInferenceException: Types Num and x do not match.

femtoml> map : @x,y. (x -> y) -> (List x) -> (List y); rec map = \f . \( <Nil, []> -> <Nil, []> | <Cons, [x, xs]> -> <Cons, [(f x), (map f xs)]> );;
map : @x, y. ((x) -> (y)) -> ((List[x]) -> (List[y]))
Nil : [] -> List[a]
Cons : [a, List[a]] -> List[a]
List : List[a]
```






