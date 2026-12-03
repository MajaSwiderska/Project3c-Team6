package edu.luc.cs.laufer.cs371.expressions

import scala.io.Source
import scala.collection.mutable
import scala.util.Try
import StatementParser.*
import Stmt.*
import Value.*
import behaviors.*
import org.json4s.native.JsonMethods.{pretty, render}

// Read-eval-print loop for MiniJS.
object MiniJsRepl:

    // Persistent memory shared by all REPL commands.
    private val store: Store = mutable.Map.empty[String, Value]

    // Reset memory when starting a new REPL integration test.
    private[expressions] def reset(): Unit =
        store.clear()

    // Process one line of input (or one complete program).
    def process(input: String): Unit =
        println("You entered: " + input)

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

                // Evaluate using the persistent store.
                // Try prevents runtime errors from terminating the REPL.
                val tryResult = Try {
                    evaluate(ast: Stmt, store)
                }

                println("It evaluates to " + tryResult)
                println("Memory: " + store)

            case Failure(msg, _) =>
                println("Couldn't parse: " + msg)

            case Error(msg, _) =>
                println("Parse error: " + msg)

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
