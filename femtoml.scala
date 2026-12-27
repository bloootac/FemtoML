object FemtoML {

	import femtoml._
	import femtoml.Scanner._
	import femtoml.Components._
	import femtoml.Semantics._
	import femtoml.TypeChecker._


	import org.sufrin.scalalr._
	import org.sufrin.scalalr.LRParser._
	import org.sufrin.utility._
	import org.sufrin.utility.PrettyPrint._

	import scala.collection.mutable.Map

	import java.nio.file.{Files, Paths}
	import scala.collection.JavaConverters._

	import Console.{GREEN, RED, BLUE, RESET}


	val error_str = s"${RED}ERROR:${RESET}"
	val femtoml_str = s"${BLUE}femtoml>${RESET} "

	// interpreter's main entry point
	def main(args: Array[String]): Unit = {
		
		// load library files
		println("Loading library...")
		var (env, typenv) = loadLibFiles()
		
		// attempt to load from argument files if given
		if (!args.isEmpty) 
			println("Loading argument files...")
			var (env2, typenv2) = loadFiles(args.toList, env, typenv)
			env = env2
			typenv = typenv2
		
		//run interactive interpreter 
		println("Running in terminal...")
		runInTerminal(env, typenv)
		
	}

	// terminal interface for interpreter
	def runInTerminal(env: Env = Map.empty, tenv: TypeContext): Unit = {
		var currentTypeEnv = tenv
		
		while (true) 
			// collect multi-line user input
			val program = collectBuffer()
			
			// parse, type-check, and interpret input
			val res = parseTypeInterpret(program, (tc, xs) => printTypeEnv(tc, currentTypeEnv, () => { for (x <- xs) println(x); println(""); currentTypeEnv = tc }), env, currentTypeEnv)
				
			// if an error occured, print it
			res match
				case Left(_)      => ()
				case Right(err)   => println(s"$error_str $err")
	}
	
	// collect user input until an empty line or a line ending with ";;" is reached
	def collectBuffer() : String = {
		val buffer = new StringBuilder
		print(femtoml_str)
		
		var line = scala.io.StdIn.readLine()
		
		while (line != null && !line.trim.endsWith(";;"))
			buffer.append(line).append("\n")
			print(">>>")
			line = scala.io.StdIn.readLine()
			
		buffer.append(line).toString
		
	}

	// given a program string, attempt to parse, type-check, and interpret it
	def parseTypeInterpret[A](program: String, cont: (TypeContext, List[Value]) => A, env: Env, typenv: TypeContext): Either[A, Throwable] = {
	
		// initialise scanner and parser
		val scanner = new FemtoMLScanner(SourceTextCursor(program))
		val parser  = org.sufrin.scalalr.LRParser.Pull[Token](Components)(scanner.sourceLocation)
		
		try {
			// run parser on input
			parser.run(scanner.next) match {
				case ACCEPTED(value) => 
				
					// Uncomment to print AST:
					value.prettyPrint()
					println("***")
					
					value match
						case p : Program => 
							try
								// run type checker on program
								runTypeChecker(p, typenv, { case (typenv2, p2) => 
									// run interpreter if type checking is successful
									evalProgram(p2, env, vs => Left(cont(typenv2, vs)))} )

							catch
								case s => Right(s)
							
				// print error message if parsing failed
				case ERRONEOUS(diagnosis) => Right(new Exception(diagnosis))
				case _                    => Right(new Exception)
			}
			
		} catch {
				case err                  => Right(err)

		}
	}
	
	// run interpreter on multiple files
	def loadFiles(filePaths: List[String], initialEnv: Env, initialTypeEnv: TypeContext): (Env, TypeContext) = {

		var env = initialEnv
		var typenv = initialTypeEnv

		for (file <- filePaths) 
		do
			val path = Paths.get(file)
			
			if (Files.exists(path)) 
				// retrieve file content
				val content = scala.io.Source.fromFile(file).getLines().mkString("\n")
				// attempt to parse, type-check, and interpret the file 
				val res = parseTypeInterpret(content, (ts, xs) => { for (x <- xs) println(x); typenv = ts }, env, typenv)
				
				// print out success/error message
				res match
					case Left(_)      => println(s"Loaded $file")
					case Right(err)   => println(s"$error_str: File $file could not be loaded. $err")
				
			else
				println(s"$error_str: File $file not found.")
				
		(env, typenv)
	}
	
	// load library files
	def loadLibFiles() : (Env, TypeContext) = {
		
		// initialise environments 	
		var env : Env = Map.empty[String, Value]
		var typenv = emptyTypeContext
		
		// get path to library folder
		val libDir = Paths.get("lib")
		
		// recursively search for files in the lib folder
		val stream = Files.walk(libDir)
		
		// compile a list of files ending in ".fml"
		val libFilePaths = stream.iterator().asScala.filter(_.getFileName.toString().endsWith(".fml")).toList
		
		// load each library file and return the environment and type context
		loadFiles(libFilePaths.map(_.toString), env, typenv)
		

	}

}



