package edu.luc.cs.laufer.cs371.expressions

import org.scalatest.funsuite.AnyFunSuite
import scala.collection.mutable
import StatementParser.*
import behaviors.*
import Expr.*
import Stmt.*
import Value.*

class TestStructure extends AnyFunSuite:

  // Parse a MiniJS program.
  private def parse(source: String): Program =
    parseAll(program, source).get

  // Create a fresh store for interpreter tests.
  private def freshStore: Store =
    mutable.Map.empty[String, Value]

  // Evaluate a program using a supplied store.
  private def run(source: String, store: Store): Value =
    evaluate(parse(source): Stmt, store)

  // Evaluate an expression using a supplied store.
  private def expression(source: String, store: Store): Value =
    evalExpr(parseAll(StatementParser.expression, source).get, store)

  // Structure creation
  test("create an empty structure"):
    val store = freshStore

    run("x = {};", store)

    store("x") match
      case Ins(fields) => assert(fields.isEmpty)
      case other => fail(s"Expected an empty structure, got $other")

  test("create a structure with multiple fields"):
    val store = freshStore

    run("x = { a: 3, b: 5 };", store)

    assert(expression("x.a", store) == Num(3))
    assert(expression("x.b", store) == Num(5))

  test("evaluate expressions when creating structure fields"):
    val store = freshStore

    run("x = { a: 3 + 4, b: 5 + 6 };", store)

    assert(expression("x.a", store) == Num(7))
    assert(expression("x.b", store) == Num(11))

  // Field selection
  test("select a field from a structure"):
    val store = freshStore

    run("x = { a: 15 };", store)

    assert(expression("x.a", store) == Num(15))

  test("select a field from a nested structure"):
    val store = freshStore

    run("x = { a: { b: { c: 25 } } };", store)

    assert(expression("x.a.b.c", store) == Num(25))

  test("select a field using an expression"):
    val store = freshStore

    run("x = { a: 3, b: 7 };", store)

    assert(expression("x.a + x.b", store) == Num(10))

  // Assignment to existing fields
  test("update an existing structure field"):
    val store = freshStore

    run("x = { a: 3 };", store)
    run("x.a = 9;", store)

    assert(expression("x.a", store) == Num(9))

  test("update a field in a deeply nested structure"):
    val store = freshStore

    run(
      "list = { head: 1, tail: { head: 2, tail: { head: 3, tail: 0 } } };",
      store
    )

    run("list.tail.tail.head = 4;", store)

    assert(expression("list.tail.tail.head", store) == Num(4))

  // Addition of new fields
  test("add a new field to an existing structure"):
    val store = freshStore

    run("x = { a: 3 };", store)
    run("x.c = 13;", store)

    assert(expression("x.a", store) == Num(3))
    assert(expression("x.c", store) == Num(13))

  test("add a new nested field"):
    val store = freshStore

    run("x = {};", store)
    run("x.a.b = 20;", store)

    assert(expression("x.a.b", store) == Num(20))

  // Shared structure references
  test("two variables can refer to the same structure"):
    val store = freshStore

    run("x = { a: 3 };", store)
    run("y = x;", store)
    run("x.a = 9;", store)

    assert(expression("x.a", store) == Num(9))
    assert(expression("y.a", store) == Num(9))

  test("nested structures can be shared"):
    val store = freshStore

    run("r = { course1: { score: 25 } };", store)
    run("r.course2 = r.course1;", store)
    run("r.course1.score = 35;", store)

    assert(expression("r.course1.score", store) == Num(35))
    assert(expression("r.course2.score", store) == Num(35))

  // Error handling
  test("selecting a nonexistent field fails"):
    val store = freshStore

    run("x = { a: 3 };", store)

    assertThrows[NoSuchFieldException] {
      expression("x.b", store)
    }

  test("selecting a field from a number fails"):
    val store = freshStore

    run("x = 5;", store)

    assertThrows[IllegalArgumentException] {
      expression("x.a", store)
    }

  // Linked-list
  test("create and traverse a linked list"):
    val store = freshStore

    run(
      "list = { head: 1, tail: { head: 2, tail: { head: 3, tail: 0 } } };",
      store
    )

    run("curr = list;", store)
    run("sum = 0;", store)

    run(
      "while (curr) { sum = sum + curr.head; curr = curr.tail; }",
      store
    )

    assert(expression("sum", store) == Num(6))
    assert(expression("curr", store) == Num(0))

  // REPL integration
  test("REPL remembers structures between separate commands"):
    MiniJsRepl.reset()

    val output = new java.io.ByteArrayOutputStream()

    try
      Console.withOut(output) {
        MiniJsRepl.process("x = { a: 7, b: 5 };")
        MiniJsRepl.process("x.a;")
      }

      val result = output.toString("UTF-8")

      assert(result.contains("Ins("))
      assert(result.contains("Num(7)"))
      assert(result.contains("Success(Num(7))"))

    finally
      MiniJsRepl.reset()

  test("REPL supports updating and adding structure fields"):
    MiniJsRepl.reset()

    val output = new java.io.ByteArrayOutputStream()

    try
      Console.withOut(output) {
        MiniJsRepl.process("x = { a: 3 };")
        MiniJsRepl.process("x.a = 9;")
        MiniJsRepl.process("x.c = 13;")
        MiniJsRepl.process("x.c;")
      }

      val result = output.toString("UTF-8")

      assert(result.contains("Num(9)"))
      assert(result.contains("Num(13)"))
      assert(result.contains("Success(Num(13))"))

    finally
      MiniJsRepl.reset()

end TestStructure