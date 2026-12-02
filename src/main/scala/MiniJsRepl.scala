package edu.luc.cs.laufer.cs371.expressions

import scala.io.Source
import scala.collection.mutable
import scala.util.Try
import StatementParser.*
import Expr.*
import Stmt.*
import Value.*
import behaviors.*
import org.json4s.native.JsonMethods.{pretty, render}

// Read-eval-print loop for MiniJS.
object MiniJsRepl:

    // Process one line of input (or one shell argument).
    def process(input: String): Unit =
        println("You entered: " + input)

        val store: Store = mutable.Map.empty
        println("Memory: " + store)

        // Parse the complete input as a program.
        parseAll(program, input) match
            case Success(ast, _) =>
                println("The parsed statements are:")
                println(ast)
                println("The corresponding JSON structure is:")
                println(pretty(render(toJson(ast))))
                println("The unparsed statements are:")
                println(Unparser.unparse(ast))

                val visibleStore: Store = mutable.Map.empty
                val tryResult = try
                    val r = evaluate(ast: Stmt, visibleStore)
                    scala.util.Success(r)
                catch case ex: Throwable => scala.util.Failure(ex)

                println("It evaluates to " + tryResult)
                println("Memory: " + visibleStore)

            case Failure(msg, _) => println("Couldn't parse: " + msg)
            case Error(msg, _)   => println("Parse error: " + msg)

    // If given an argument, treat it as a one-shot program.
    // Otherwise, read standard input line by line.
    def main(args: Array[String]): Unit =
        if args.nonEmpty then
            process(args.mkString(" "))
        else
            print("minijs> ")
            Source.stdin.getLines().foreach { line =>
                process(line)
                print("minijs> ")
            }
end MiniJsRepl