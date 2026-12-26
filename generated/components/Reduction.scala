

package femtoml
object Reduction {



	import femtoml.AST._



def reduction(dol$START:  org.sufrin.scalalr.SourceLocation, dol$END:  org.sufrin.scalalr.SourceLocation, n: Int): PartialFunction[List[Any], Any] = n match {
 /* program: Program =  {  EmptyStmt  }  */
 case 1 => 
  { case List() =>  EmptyStmt } 
 /* program: Program = expr `;;` program {  SeqStmt($expr, $program)  }  */
 case 2 => 
  { case List(dol$expr: Expr, _, dol$program: Program) =>  SeqStmt(dol$expr, dol$program) } 
 /* program: Program = decl `;;` program {  SeqStmt($decl, $program)  }  */
 case 3 => 
  { case List(dol$decl: Decl, _, dol$program: Program) =>  SeqStmt(dol$decl, dol$program) } 
 /* expr: Expr = cons_expr {  $cons_expr  }  */
 case 4 => 
  { case List(dol$cons_expr: Expr) =>  dol$cons_expr } 
 /* expr: Expr = `\` ID `.` expr {  Fun($ID, $expr)  }  */
 case 5 => 
  { case List( _ , dol$ID: String,  _ , dol$expr: Expr) =>  Fun(dol$ID, dol$expr) } 
 /* expr: Expr = `\` `(` cases: S_1 `)` {  CaseFun($cases)  }  */
 case 6 => 
  { case List( _ ,  _ , dol$cases: List[Tuple2[Expr @unchecked,Expr @unchecked] @unchecked],  _ ) => 
        CaseFun(dol$cases)
  }
 /* expr: Expr = `let` decl `in` expr {  Let($decl, $expr)  }  */
 case 7 => 
  { case List( _ , dol$decl: Decl,  _ , dol$expr: Expr) =>  Let(dol$decl, dol$expr) } 
 /* cons_expr: Expr = a: app_expr `::` b: cons_expr {  Constructor("Cons", List($a, $b))  }  */
 case 8 => 
  { case List(dol$a: Expr, _, dol$b: Expr) =>  Constructor("Cons", List(dol$a, dol$b)) } 
 /* cons_expr: Expr = app_expr {  $app_expr  }  */
 case 9 => 
  { case List(dol$app_expr: Expr) =>  dol$app_expr } 
 /* app_expr: Expr = a: app_expr b: const_expr {  Apply($a, $b)  }  */
 case 10 => 
  { case List(dol$a: Expr, dol$b: Expr) =>  Apply(dol$a, dol$b) } 
 /* app_expr: Expr = const_expr {  $const_expr  }  */
 case 11 => 
  { case List(dol$const_expr: Expr) =>  dol$const_expr } 
 /* const_expr: Expr = NUM {  Num($NUM)  }  */
 case 12 => 
  { case List(dol$NUM: Long) =>  Num(dol$NUM) } 
 /* const_expr: Expr = CHAR {  Character($CHAR)  }  */
 case 13 => 
  { case List(dol$CHAR: Char) =>  Character(dol$CHAR) } 
 /* const_expr: Expr = ID {  Identifier($ID)   }  */
 case 14 => 
  { case List(dol$ID: String) =>  Identifier(dol$ID) } 
 /* const_expr: Expr = list {  $list  }  */
 case 15 => 
  { case List(dol$list: Expr) =>  dol$list } 
 /* const_expr: Expr = `(` a: expr `,` b: expr `)` {  Constructor("Pair", List($a, $b))  }  */
 case 16 => 
  { case List( _ , dol$a: Expr,  _ , dol$b: Expr,  _ ) => 
        Constructor("Pair", List(dol$a, dol$b))
  }
 /* const_expr: Expr = `(` expr `)` {  $expr  }  */
 case 17 => 
  { case List( _ , dol$expr: Expr,  _ ) =>  dol$expr } 
 /* list: Expr = `[` `]` {  Constructor("Nil", List.empty)  }  */
 case 18 => 
  { case List( _ ,  _ ) =>  Constructor("Nil", List.empty) } 
 /* list: Expr = `[` comma_list `]` {  $comma_list  }  */
 case 19 => 
  { case List( _ , dol$comma_list: Expr,  _ ) =>  dol$comma_list } 
 /* comma_list: Expr = a: expr `,` b: comma_list {  Constructor("Cons", List($a, $b))  }  */
 case 20 => 
  { case List(dol$a: Expr, _, dol$b: Expr) =>  Constructor("Cons", List(dol$a, dol$b)) } 
 /* comma_list: Expr = expr {  Constructor("Cons", List($expr, Constructor("Nil", List.empty)))  }  */
 case 21 => 
  { case List(dol$expr: Expr) => 
        Constructor("Cons", List(dol$expr, Constructor("Nil", List.empty)))
  }
 /* cons_patt: Expr = a: constructor_patt `::` b: cons_patt {  Constructor("Cons", List($a, $b))  }  */
 case 22 => 
  { case List(dol$a: Expr, _, dol$b: Expr) =>  Constructor("Cons", List(dol$a, dol$b)) } 
 /* cons_patt: Expr = constructor_patt {  $constructor_patt  }  */
 case 23 => 
  { case List(dol$constructor_patt: Expr) =>  dol$constructor_patt } 
 /* constructor_patt: Expr = ID args: S_2 {  Constructor($ID, $args)  }  */
 case 24 => 
  { case List(dol$ID: String, dol$args: List[Expr @unchecked]) => 
        Constructor(dol$ID, dol$args)
  }
 /* constructor_patt: Expr = patt_expr {  $patt_expr  }  */
 case 25 => 
  { case List(dol$patt_expr: Expr) =>  dol$patt_expr } 
 /* patt_expr: Expr = NUM {  Num($NUM)  }  */
 case 26 => 
  { case List(dol$NUM: Long) =>  Num(dol$NUM) } 
 /* patt_expr: Expr = CHAR {  Character($CHAR)  }  */
 case 27 => 
  { case List(dol$CHAR: Char) =>  Character(dol$CHAR) } 
 /* patt_expr: Expr = ID {  Identifier($ID)   }  */
 case 28 => 
  { case List(dol$ID: String) =>  Identifier(dol$ID) } 
 /* patt_expr: Expr = `[` `]` {  Constructor("Nil", List.empty)  }  */
 case 29 => 
  { case List( _ ,  _ ) =>  Constructor("Nil", List.empty) } 
 /* patt_expr: Expr = `(` cons_patt `)` {  $cons_patt  }  */
 case 30 => 
  { case List( _ , dol$cons_patt: Expr,  _ ) =>  dol$cons_patt } 
 /* pattern: Tuple2[Expr,Expr] = a: cons_patt `->` b: expr {  ($a, $b)  }  */
 case 31 => 
  { case List(dol$a: Expr, _, dol$b: Expr) =>  (dol$a, dol$b) } 
 /* type_expr: TypeExpr = type_expr_body {  $type_expr_body  }  */
 case 32 => 
  { case List(dol$type_expr_body: TypeExpr) =>  dol$type_expr_body } 
 /* type_expr: TypeExpr = `@` args: S_3 `.` type_expr {  PolyType($args, $type_expr)  }  */
 case 33 => 
  { case List( _ , dol$args: List[String @unchecked],  _ , dol$type_expr: TypeExpr) => 
        PolyType(dol$args, dol$type_expr)
  }
 /* type_expr_body: TypeExpr = a: type_expr_app `->` b: type_expr_body {  FunType($a, $b)  }  */
 case 34 => 
  { case List(dol$a: TypeExpr, _, dol$b: TypeExpr) =>  FunType(dol$a, dol$b) } 
 /* type_expr_body: TypeExpr = type_expr_app {  $type_expr_app  }  */
 case 35 => 
  { case List(dol$type_expr_app: TypeExpr) =>  dol$type_expr_app } 
 /* type_expr_app: TypeExpr = ID args: S_4 {  ConstructorType($ID, $args)  }  */
 case 36 => 
  { case List(dol$ID: String, dol$args: List[TypeExpr @unchecked]) => 
        ConstructorType(dol$ID, dol$args)
  }
 /* type_expr_app: TypeExpr = type_expr_atom {  $type_expr_atom              }  */
 case 37 => 
  { case List(dol$type_expr_atom: TypeExpr) =>  dol$type_expr_atom } 
 /* type_expr_atom: TypeExpr = `Num` {  NumType  }  */
 case 38 => 
  { case List(_) =>  NumType } 
 /* type_expr_atom: TypeExpr = `Char` {  CharType  }  */
 case 39 => 
  { case List(_) =>  CharType } 
 /* type_expr_atom: TypeExpr = ID {  VarType($ID)  }  */
 case 40 => 
  { case List(dol$ID: String) =>  VarType(dol$ID) } 
 /* type_expr_atom: TypeExpr = `(` type_expr `)` {  $type_expr  }  */
 case 41 => 
  { case List( _ , dol$type_expr: TypeExpr,  _ ) =>  dol$type_expr } 
 /* decl: Decl = ID `=` expr {  ValDec($ID, $expr)  }  */
 case 42 => 
  { case List(dol$ID: String, _, dol$expr: Expr) =>  ValDec(dol$ID, dol$expr) } 
 /* decl: Decl = a: decl `and` b: decl {  AndDec($a, $b)  }  */
 case 43 => 
  { case List(dol$a: Decl, _, dol$b: Decl) =>  AndDec(dol$a, dol$b) } 
 /* decl: Decl = a: decl `;` b: decl {  SeqDec($a, $b)  }  */
 case 44 => 
  { case List(dol$a: Decl, _, dol$b: Decl) =>  SeqDec(dol$a, dol$b) } 
 /* decl: Decl = `rec` ID `=` expr {  RecDec(ValDec($ID, $expr))  }  */
 case 45 => 
  { case List( _ , dol$ID: String,  _ , dol$expr: Expr) => 
        RecDec(ValDec(dol$ID, dol$expr))
  }
 /* decl: Decl = ID `:` type_expr {  HasType($ID, $type_expr)  }  */
 case 46 => 
  { case List(dol$ID: String, _, dol$type_expr: TypeExpr) => 
        HasType(dol$ID, dol$type_expr)
  }
 /* decl: Decl = `data` ID vars: S_5 `=` constructors: S_6 {  DataDec($ID, $vars, $constructors)  }  */
 case 47 => 
  { case List( _ , dol$ID: String, dol$vars: List[String @unchecked],  _ , dol$constructors: List[Tuple2[String @unchecked,List[TypeExpr @unchecked] @unchecked] @unchecked]) => 
        DataDec(dol$ID, dol$vars, dol$constructors)
  }
 /* constructor_arg: Tuple2[String,List[TypeExpr @unchecked]] = ID args: S_7 {  ($ID, $args)  }  */
 case 48 => 
  { case List(dol$ID: String, dol$args: List[TypeExpr @unchecked]) =>  (dol$ID, dol$args) } 
 /* S_1_L: List[Tuple2[Expr @unchecked,Expr @unchecked]] = pattern { List($pattern) }  */
 case 49 => 
  { case List(dol$pattern: Tuple2[Expr @unchecked,Expr @unchecked]) =>  List(dol$pattern) } 
 /* S_1_L: List[Tuple2[Expr @unchecked,Expr @unchecked]] = S_1_L `|` pattern { $pattern :: $S_1_L }  */
 case 50 => 
  { case List(dol$S_1_L: List[Tuple2[Expr @unchecked,Expr @unchecked] @unchecked], _, dol$pattern: Tuple2[Expr @unchecked,Expr @unchecked]) => 
        dol$pattern :: dol$S_1_L
  }
 /* S_1: List[Tuple2[Expr @unchecked,Expr @unchecked]] =  { Nil }  */
 case 51 => 
  { case List() =>  Nil } 
 /* S_1: List[Tuple2[Expr @unchecked,Expr @unchecked]] = S_1_L { $S_1_L.reverse }  */
 case 52 => 
  { case List(dol$S_1_L: List[Tuple2[Expr @unchecked,Expr @unchecked] @unchecked]) => 
        dol$S_1_L.reverse
  }
 /* S_2_L: List[Expr] = patt_expr { List($patt_expr) }  */
 case 53 => 
  { case List(dol$patt_expr: Expr) =>  List(dol$patt_expr) } 
 /* S_2_L: List[Expr] = S_2_L patt_expr { $patt_expr :: $S_2_L }  */
 case 54 => 
  { case List(dol$S_2_L: List[Expr @unchecked], dol$patt_expr: Expr) => 
        dol$patt_expr :: dol$S_2_L
  }
 /* S_2: List[Expr] = S_2_L { $S_2_L.reverse }  */
 case 55 => 
  { case List(dol$S_2_L: List[Expr @unchecked]) =>  dol$S_2_L.reverse } 
 /* S_3_L: List[String] = ID { List($ID) }  */
 case 56 => 
  { case List(dol$ID: String) =>  List(dol$ID) } 
 /* S_3_L: List[String] = S_3_L `,` ID { $ID :: $S_3_L }  */
 case 57 => 
  { case List(dol$S_3_L: List[String @unchecked], _, dol$ID: String) => 
        dol$ID :: dol$S_3_L
  }
 /* S_3: List[String] =  { Nil }  */
 case 58 => 
  { case List() =>  Nil } 
 /* S_3: List[String] = S_3_L { $S_3_L.reverse }  */
 case 59 => 
  { case List(dol$S_3_L: List[String @unchecked]) =>  dol$S_3_L.reverse } 
 /* S_4_L: List[TypeExpr] = type_expr_atom { List($type_expr_atom) }  */
 case 60 => 
  { case List(dol$type_expr_atom: TypeExpr) =>  List(dol$type_expr_atom) } 
 /* S_4_L: List[TypeExpr] = S_4_L type_expr_atom { $type_expr_atom :: $S_4_L }  */
 case 61 => 
  { case List(dol$S_4_L: List[TypeExpr @unchecked], dol$type_expr_atom: TypeExpr) => 
        dol$type_expr_atom :: dol$S_4_L
  }
 /* S_4: List[TypeExpr] = S_4_L { $S_4_L.reverse }  */
 case 62 => 
  { case List(dol$S_4_L: List[TypeExpr @unchecked]) =>  dol$S_4_L.reverse } 
 /* S_5_L: List[String] = ID { List($ID) }  */
 case 63 => 
  { case List(dol$ID: String) =>  List(dol$ID) } 
 /* S_5_L: List[String] = S_5_L ID { $ID :: $S_5_L }  */
 case 64 => 
  { case List(dol$S_5_L: List[String @unchecked], dol$ID: String) =>  dol$ID :: dol$S_5_L } 
 /* S_5: List[String] =  { Nil }  */
 case 65 => 
  { case List() =>  Nil } 
 /* S_5: List[String] = S_5_L { $S_5_L.reverse }  */
 case 66 => 
  { case List(dol$S_5_L: List[String @unchecked]) =>  dol$S_5_L.reverse } 
 /* S_6_L: List[Tuple2[String @unchecked,List[TypeExpr @unchecked] @unchecked]] = constructor_arg { List($constructor_arg) }  */
 case 67 => 
  { case List(dol$constructor_arg: Tuple2[String @unchecked,List[TypeExpr @unchecked] @unchecked]) => 
        List(dol$constructor_arg)
  }
 /* S_6_L: List[Tuple2[String @unchecked,List[TypeExpr @unchecked] @unchecked]] = S_6_L `|` constructor_arg { $constructor_arg :: $S_6_L }  */
 case 68 => 
  { case List(dol$S_6_L: List[Tuple2[String @unchecked,List[TypeExpr @unchecked] @unchecked] @unchecked], _, dol$constructor_arg: Tuple2[String @unchecked,List[TypeExpr @unchecked] @unchecked]) => 
        dol$constructor_arg :: dol$S_6_L
  }
 /* S_6: List[Tuple2[String @unchecked,List[TypeExpr @unchecked] @unchecked]] = S_6_L { $S_6_L.reverse }  */
 case 69 => 
  { case List(dol$S_6_L: List[Tuple2[String @unchecked,List[TypeExpr @unchecked] @unchecked] @unchecked]) => 
        dol$S_6_L.reverse
  }
 /* S_7_L: List[TypeExpr] = type_expr_atom { List($type_expr_atom) }  */
 case 70 => 
  { case List(dol$type_expr_atom: TypeExpr) =>  List(dol$type_expr_atom) } 
 /* S_7_L: List[TypeExpr] = S_7_L type_expr_atom { $type_expr_atom :: $S_7_L }  */
 case 71 => 
  { case List(dol$S_7_L: List[TypeExpr @unchecked], dol$type_expr_atom: TypeExpr) => 
        dol$type_expr_atom :: dol$S_7_L
  }
 /* S_7: List[TypeExpr] =  { Nil }  */
 case 72 => 
  { case List() =>  Nil } 
 /* S_7: List[TypeExpr] = S_7_L { $S_7_L.reverse }  */
 case 73 => 
  { case List(dol$S_7_L: List[TypeExpr @unchecked]) =>  dol$S_7_L.reverse } 

 }

}
