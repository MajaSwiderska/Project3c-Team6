package edu.luc.cs.laufer.cs371.expressions

import org.scalatest.funsuite.AnyFunSuite
import scala.collection.mutable
import scala.util.Try
import StatementParser.*
import behaviors.* 
import Expr.*
import Stmt.*
import Value.*

class TestInterpreter extends AnyFunSuite:

  private def parse(source: String): Program =
    parseAll(program, source).get

  private def run(source: String): (Value, Store) =
    val store: Store = mutable.Map.empty
    val result = evaluate(parse(source): Stmt, store)
    (result, store)

  test("assignment defines a variable"):
    val (_, s) = run("x = 5;")
    assert(s("x") == Value.Num(5))

  test("assignment evaluates to void"):
    val (r, _) = run("x = 5;")
    assert(r == Value.Num(0))

  test("variable lookup after assignment"):
    val (_, s) = run("x = 3; x;")
    assert(s("x") == Value.Num(3))

  test("reassignment updates the store"):
    val (r, s) = run("x = 1; x = 2;")
    assert(s("x") == Value.Num(2))

  test ("block returns value of last statement"):
    val (r, s) = run("{ x = 7; x; }")
    assert(r == Value.Num(7))
    assert(s("x") == Value.Num(7))

  test("if-then taken when guard is true"):
    val (_, s) = run("if (1) { x = 2; } else { x = 3; }")
    assert(s("x") == Value.Num(2))

  test("else taken when guard is false"):
    val (_, s) = run("if (0) { x = 2; } else { x = 3; }")
    assert(s("x") == Value.Num(3))

  test("if with no else, false guard"):
    val (_, s) = run("x = 1; if (0) { x = 2; }")
    assert(s("x") == Value.Num(1))

  test("while loop from spec"):
    val (_, s) = run("x = 2; y = 3; r = 0; while (y) { r = r + x; y = y - 1;}")
    assert(s("y") == Value.Num(0))
    assert(s("r") == Value.Num(6))
    assert(s("x") == Value.Num(2))

  test("while loop with false guard runs zero times"):
    val (_, s) = run("x = 1; while (0) { x = 2; }")
    assert(s("x") == Value.Num(1))

  test("unbound variable fails"):
    val result = evaluate(parse("z;"))
    assert(result.isFailure)

  test("evaluare Try wrapper returns Success on valid program"):
    val result = evaluate(parse("x = 5; x;"))
    assert(result.isSuccess)
    assert(result.get == Value.Num(5))

end TestInterpreter