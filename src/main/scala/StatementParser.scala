package edu.luc.cs.laufer.cs371.expressions

import scala.util.parsing.combinator.JavaTokenParsers
import Expr.* 
import Stmt.* 

//So the reason why the expression grammar is duplicated here instead of importing ASTBuilder is because eacj JavaTokenParsers instance is independent
//I can't compose Parsers from two different instances, I tried it and it doesn't compile so I redefined the small expression grammar locally
object StatementParser extends JavaTokenParsers:
    //Needed so `==` on `~` values compiles with strictEquality
    given [A, B](using CanEqual[A, A], CanEqual[B, B]): CanEqual[A ~ B, A ~ B] = CanEqual.derived

    //Can't use "if"/"else"/"while" as variable names or else `if (1) {...}` would get parsed as a varaible called `if`.
    //`^?` means parse ident if this predicate holds
    private val reserved = Set("if", "else", "while", "function")
    private def identifier: Parser[String] = 
        ident ^? { case s if !reserved.contains(s) => s }

    //Expression grammar
    //expression ::= term {{ "+" | "-" } term }*
    //`rep` matches zero or more, then foldLeft builds the left associative chain the grammar implies
    def expression: Parser[Expr] = term ~ rep(("+" | "-") ~ term) ^^
        { case first ~ rest => rest.foldLeft(first) {
            case (acc, "+" ~ t) => Plus(acc, t)
            case (acc, "-" ~ t) => Minus(acc, t)
        } }

    //term ::= factor { { "*" | "/" | "%" } factor }*
    def term: Parser[Expr] = factor ~ rep(("*" | "/" | "%") ~ factor) ^^
        { case first ~ rest => rest.foldLeft(first) {
            case (acc, "*" ~ f) => Times(acc, f)
            case (acc, "/" ~ f) => Div(acc, f)
            case (acc, "%" ~ f) => Mod(acc, f)
        } }

    private def digits: Parser[String] = "\\d+".r

    private def closureParams: Parser[List[String]] =
        "(" ~> repsep(identifier, ",") <~ ")"

    private def closureLiteral: Parser[Expr] =
        "function" ~> closureParams ~ block ^^
            { case ps ~ b => Closure(ps, b) }

    // factor ::= ident { "." ident }* | number | "+" factor | "-" factor | "(" expr ")" | struct
    def factor: Parser[Expr] = 
        digits ^^ (s => Constant(s.toInt))
        | (identifier ~ rep("." ~> identifier) ~ opt("(" ~> repsep(expression, ",") <~ ")")) ^^ {
            case (root ~ Nil) ~ None =>
                Variable(root)
            case (root ~ Nil) ~ Some(args) =>
                Call(Variable(root), args)
            case (root ~ (f :: fs)) ~ None =>
                (f :: fs).foldLeft[Expr](Variable(root))(Select(_, _))
            case (root ~ (f :: fs)) ~ Some(args) =>
                val sel = (f :: fs).foldLeft[Expr](Variable(root))(Select(_, _))
                Call(sel, args)
          }
        | closureLiteral
        | "+" ~> factor
        | "-" ~> factor ^^ (e => UMinus(e))
        | "(" ~> expression <~ ")"
        | struct

    //Statments
    //block ::= "{" statement* "}"
    //`ss*` unpacks the list into varargs so `Block(stmts: Stmt*)` gets them
    def block: Parser[Block] =
        "{" ~> rep(statement) <~ "}" ^^ (ss => Block(ss*))

    // assignment ::= ident { "." ident }* "=" expression ";"
    def assignment: Parser[Assign] =
        (identifier ~ rep("." ~> identifier)) ~ ("=" ~> expression <~ ";") ^^ {
            case (root ~ Nil) ~ e => Assign(root, Nil, e)
            case (root ~ (f :: fs)) ~ e => Assign(root, f :: fs, e)
        }

    // struct ::= "{" "}" | "{" field { "," field }* "}"
    def struct: Parser[Expr] = 
        "{" ~> repsep(field, ",") <~ "}" ^^ (fs => Struct(fs))

    // field  ::= ident ":" expr
    def field: Parser[(String, Expr)] =
        (identifier <~ ":") ~ expression ^^ { case n ~ e => (n, e) }

    //conditional ::= "if" "(" expression ")" block [ "else" block] `opt` gives Some(block) if else is there, none if not
    //Missing else becomes an empty Block() so every Cond has two branches
    def conditional: Parser[Cond] =
        ("if" ~ "(" ~> expression <~ ")") ~ block ~ opt("else" ~> block) ^^
            { case g ~ t ~ e => Cond( g, t, e.getOrElse(Block())) }

    //loop ::= "while" "(" expression ")" block
    def loop: Parser[Loop] = 
        ("while" ~ "(" ~> expression <~ ")") ~ block ^^ { case g ~ b => Loop(g, b) }

    //statement ::= assignment | conditional | loop | block | expression ";"
    //important order: assignment first, otherwise `x = 5;` gets parsed as ExprSStmt(Variable("x")) and then chokes on the `=`
    //`|` tries alternatives left to right so if assignment fails it falls through
    def statement: Parser[Stmt] =
        assignment
        | conditional
        | loop
        | block
        | (expression <~ ";") ^^ (e => ExprStmt(e))

    //program ::= statement* (a block without braces)
    def program: Parser[Program] =
        rep(statement) ^^ (ss => Block(ss*))
    
    def repl: Parser[Program] = program

end StatementParser

