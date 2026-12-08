package edu.luc.cs.laufer.cs371.expressions

import util.Try
import org.json4s.JsonAST.{JValue, JObject, JString, JArray, JInt}
import Expr.*
import Stmt.*

//Runtime value, for now, the only alternatibe is an integer
enum Value derives CanEqual:
  case Num(value: Int)
  case Ins(fields: scala.collection.mutable.Map[String, Value])
  case Fn(params: List[String], body: Block, env: Store)

//mutable store mapping variable names to runtime values
type Store = scala.collection.mutable.Map[String, Value]

//Everything that "does something" with the AST: evaluate, size, height, toJson
//All of them are structural recursion: case on the shape recurse on the children combine
object behaviors:
  
  //Evaluate (expressions only, project 3a has no enviroment)
  //Private helper that can throw, the prublic `evaluate` wraps it in Try
  private def evaluateR(e: Expr): Int = e match
    case Constant(c) => c
    //No environment means no variable is an error, try turn this into Failure so the REPL won't crash
    case Variable(n) => throw new IllegalArgumentException(s"unbound variable: $n")
    case UMinus(r)   => -evaluateR(r)
    case Plus(l, r)  => evaluateR(l) + evaluateR(r)
    case Minus(l, r) => evaluateR(l) - evaluateR(r)
    case Times(l, r) => evaluateR(l) * evaluateR(r)
    case Div(l, r)   => evaluateR(l) / evaluateR(r)
    case Mod(l, r)   => evaluateR(l) % evaluateR(r)
    case Struct(_)   => throw new UnsupportedOperationException("Struct needs store")
    case Select(_, _) => throw new UnsupportedOperationException("Select needs store")
    case Closure(_, _) => throw new UnsupportedOperationException("Closure needs store")
    case Call(_, _) => throw new UnsupportedOperationException("Call needs store")

  def evaluate(e: Expr): Try[Int] = Try(evaluateR(e))

  //Size: number of AST nodes
  def size(e: Expr): Int = e match
    case Constant(_) => 1
    case Variable(_) => 1
    case UMinus(r)   => 1 + size(r)
    case Plus(l, r)  => 1 + size(l) + size(r)
    case Minus(l, r) => 1 + size(l) + size(r)
    case Times(l, r) => 1 + size(l) + size(r)
    case Div(l, r)   => 1 + size(l) + size(r)
    case Mod(l, r)   => 1 + size(l) + size(r)
    case Struct(fields) => 1 + fields.map((_, e) => size(e)).sum
    case Select(t, _) => 1 + size(t)
    case Closure(_, body) => 1 + sizeStmt(body)
    case Call(t, args) => 1 + size(t) + args.map(size).sum

  private def sizeStmt(s: Stmt): Int = s match
    case ExprStmt(e) => 1 + size(e)
    case Assign(_, _, e) => 1 + size(e)
    case Cond(g, t, e) => 1 + size(g) + sizeStmt(t) + sizeStmt(e)
    case Loop(g, b) => 1 + size(g) + sizeStmt(b)
    case Block(ss*) => 1 + ss.map(sizeStmt).sum

  //Height: longest root to leaf path, leaves counts as 1
  def height(e: Expr): Int = e match
    case Constant(_) => 1
    case Variable(_) => 1
    case UMinus(r)   => 1 + height(r)
    case Plus(l, r)  => 1 + math.max(height(l), height(r))
    case Minus(l, r) => 1 + math.max(height(l), height(r))
    case Times(l, r) => 1 + math.max(height(l), height(r))
    case Div(l, r)   => 1 + math.max(height(l), height(r))
    case Mod(l, r)   => 1 + math.max(height(l), height(r))
    case Struct(fields) => 1 + (if fields.isEmpty then 0 else fields.map((_, e) => height(e)).max)
    case Select(t, _)   => 1 + height(t)
    case Closure(_, body) => 1 + heightStmt(body)
    case Call(t, args) => 1 + math.max(height(t), if args.isEmpty then 0 else args.map(height).max)

  private def heightStmt(s: Stmt): Int = s match
    case ExprStmt(e) => 1 + height(e)
    case Assign(_, _, e) => 1 + height(e)
    case Cond(g, t, e) => 1 + math.max(height(g), math.max(heightStmt(t), heightStmt(e)))
    case Loop(g, b) => 1 + math.max(height(g), heightStmt(b))
    case Block(ss*) => 1 + (if ss.isEmpty then 0 else ss.map(heightStmt).max)

  //JSON for expressions
  def toJson(e: Expr): JValue = e match
    case Constant(c) => JInt(c)
    //Wrap the variable name in an object so it isn't confused with a string constant
    case Variable(n) => JObject("Variable" -> JString(n))
    //Unary case: {"UMinus": inner}
    case UMinus(r)   => JObject(e.productPrefix -> toJson(r))
    //n-ary case: {"Plus": [child1, child2]} etc
    //productPrefic gives the case name, productElement(i) gives children
    case Struct(fields) =>
      JObject("Struct" -> JObject(
        fields.map((n, fe) => n -> toJson(fe))*
      ))
    case Select(t, f) =>
      JObject("Select" -> JObject(
        "target" -> toJson(t),
        "field"  -> JString(f)
      ))
    case Closure(params, body) =>
      JObject("Closure" -> JObject(
        "params" -> JArray(params.map(JString(_)).toList)
      ))
    case Call(target, args) =>                                               
      JObject("Call" -> JObject(
        "target" -> toJson(target),
        "args"   -> JArray(args.map(toJson(_)).toList)
      ))
    case p =>
      JObject(p.productPrefix -> JArray(
        (0 until p.productArity).map(i =>
          toJson(p.productElement(i).asInstanceOf[Expr])).toList
      ))

  //JSON for statements
  def toJson(s: Stmt): JValue = s match
    case ExprStmt(e) =>
      JObject("ExprStmt" -> toJson(e))
    case Assign(root, Nil, e) =>
      JObject("Assign" -> JObject(
        "root" -> JString(root),
        "expr" -> toJson(e)
      ))
    case Assign(root, path, e) =>
      JObject("Assign" -> JObject(
        "root" -> JString(root),
        "path" -> JArray(path.map(JString(_)).toList),
        "expr" -> toJson(e)
      ))
    case Cond(g, t, e) =>
      JObject("Cond" -> JObject(
        "guard" -> toJson(g),
        "then"  -> toJson(t),
        "else"  -> toJson(e)
      ))
    case Loop(g, b) =>
      JObject("Loop" -> JObject(
        "guard" -> toJson(g),
        "body"  -> toJson(b)
      ))
    //Block -> JSON array of its statements
    case Block(ss*) =>
      JObject("Block" -> JArray(ss.map(toJson(_)).toList))

  //Program is a block so just delegate
  def toJson(p: Program): JValue = toJson(p: Stmt)

  //void is what assignment, loop and empty block evaluate to
  //the specs example output shows Num(0) for these
  private def void: Value = Value.Num(0)

  private def asNum(v: Value): Int = v match
    case Value.Num(n) => n
    case Value.Ins(_) =>
      throw new IllegalArgumentException(s"expected number, got structure: $v")

  //JavaScript-style truthiness: zero is false, nonzero numbers and structures are true
  private def isTruthy(v: Value): Boolean = v match
    case Value.Num(n) => n != 0
    case Value.Ins(_) => true
    case Value.Fn(_, _, _) => true

  //evaluate a single expression against the store, variable look themselves up in the store
  //a missing variable throws NoSuchFieldException
  def evalExpr(e: Expr, store: Store): Value = e match
    case Constant(c) => Value.Num(c)
    case Variable(n) =>
      store.getOrElse(n, throw new NoSuchFieldException(n))
    case UMinus(r) => Value.Num(-asNum(evalExpr(r, store)))
    case Plus(l, r) => Value.Num(asNum(evalExpr(l, store)) + asNum(evalExpr(r, store)))
    case Minus(l, r) => Value.Num(asNum(evalExpr(l, store)) - asNum(evalExpr(r, store)))
    case Times(l, r) => Value.Num(asNum(evalExpr(l, store)) * asNum(evalExpr(r, store)))
    case Div(l, r) => Value.Num(asNum(evalExpr(l, store)) / asNum(evalExpr(r, store)))
    case Mod(l, r) => Value.Num(asNum(evalExpr(l, store)) % asNum(evalExpr(r, store)))
    case Struct(fields) =>
      val m: scala.collection.mutable.Map[String, Value] =
        scala.collection.mutable.Map.empty
      for (n, fe) <- fields do m(n) = evalExpr(fe, store)
      Value.Ins(m)
    case Select(target, field) =>
      val t = evalExpr(target, store)
      t match
        case Value.Ins(fields) =>
          fields.getOrElse(field, throw new NoSuchFieldException(s".$field")) match
            case Value.Fn(params, body, env) =>
              val boundEnv: Store = scala.collection.mutable.Map(env.toSeq*)
              boundEnv("this") = t
              Value.Fn(params, body, boundEnv)
            case other => other
        case _ =>
          throw new IllegalArgumentException(s"cannot select .$field on $t")
    case Closure(params, body) =>
      Value.Fn(params, body, store)
    case Call(target, args) =>
      val callee = evalExpr(target, store)
      callee match
        case Value.Fn(params, body, env) =>
          if params.length != args.length then
            throw new IllegalArgumentException(
              s"arity mismatch: expected ${params.length}, got ${args.length}")
          val argVals = args.map(a => evalExpr(a, store))
          val callEnv: Store = scala.collection.mutable.Map(env.toSeq*)
          for (p, v) <- params.zip(argVals) do callEnv(p) = v
          evalBlock(body, callEnv)
        case _ => throw new IllegalArgumentException(s"not callable: $callee")
  private def evalBlock(b: Block, store: Store): Value = b match
    case Block(ss*) =>
      var result: Value = void
      for st <- ss do result = evaluate(st, store)
      result

  //evaluate a statement against the store and return its value
  //void producing statements return Num(0)
  //expressions and blocks return their actual value
  def evaluate(s: Stmt, store: Store): Value = s match
    //"expr ; " evaluate for side effects, produce void
    case ExprStmt(e) =>
      evalExpr(e, store)
    
    case Assign(root, Nil, e) =>
      val v = evalExpr(e, store)
      store(root) = v
      void

    case Assign(root, path, e) =>
      val v = evalExpr(e, store)
      def setField(current: Value, remaining: List[String]): Unit =
        (current, remaining) match
          case (Value.Ins(fields), last :: Nil) =>
            fields(last) = v
          case (Value.Ins(fields), h :: rest) =>
            fields.get(h) match
              case Some(next) => setField(next, rest)
              case None =>
                val fresh: scala.collection.mutable.Map[String, Value] =
                  scala.collection.mutable.Map.empty
                val ins = Value.Ins(fresh)
                fields(h) = ins
                setField(ins, rest)
          case _ =>
            throw new IllegalArgumentException(
              s"cannot assign field on non-structure: $current")
      val rootVal = store.getOrElse(root,
        throw new NoSuchFieldException(root))
      setField(rootVal, path)
      void

    //"ig (guard) then else else" evaluate guard, run chosen branch
    case Cond(g, t, e) =>
      if isTruthy(evalExpr(g, store)) then evaluate(t, store)
      else evaluate(e, store)

    //"while (guard) body" loop until guard is falsy
    //the () at the end makes the loop bodys type Unit, which avoids a "discarded non-Unit value" warning
    case Loop(g, b) =>
      while isTruthy(evalExpr(g, store)) do 
        evaluate(b, store)
        ()
      void

    //"{ stmt* }" run in order, return value of last statement.
    //empty block returns void (matches the spec's Num(0)).
    case Block(ss*) =>
      var result: Value = void
      for st <- ss do result = evaluate(st, store)
      result

  //top-level, run a Program against a fresh empty store.
  //wrapped in Try so a NoSuchFieldException becomes Failure and the REPL doesn't crash.  
  def evaluate(p: Program): Try[Value] =
    Try {
      val store: Store = scala.collection.mutable.Map.empty
      evaluate(p: Stmt, store)
    }

end behaviors
