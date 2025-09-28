package cigrid

import ast._

import utest._
import scala.io.Source
import scala.collection.BufferedIterator
import cigrid.backend.CodeGenertor
import cigrid.ir.ASTToIRTranslator

object CigridTest extends TestSuite {
    val tests = Tests {
        // test("test1") {
        //     val lexer = new Lexer()
        //     lexer.reset(Source.fromFile("src/test/scala/cigrid/lexertest.txt").buffered)
        //     lexer.enable_buffer()
        //     lexer.lex_all()
        //     println("Test Pass!")
        // }
        // test("test1") {
        //     val lexer  = new Lexer()
        //     lexer.reset(Source.fromFile("test.c").buffered)
        //     lexer.enable_buffer()
        //     val parser = new Parser(lexer)
        //     println(parser.parse().map(_.toString() + '\n').reduce(_ + _))
        //     println("Test Pass!")
        // }
        // test("test2") {
        //     val lexer      = new Lexer()
        //     lexer.reset(Source.fromFile("test.c").buffered)
        //     lexer.enable_buffer()
        //     val parser     = new Parser(lexer)
        //     val semchecker = new SemanticChecker(true, true)
        //     val stmtlist   = parser.parse()
        //     semchecker.check(stmtlist)
        //     println(stmtlist.map(_.toString() + '\n').reduce(_ + _))
        //     println("Test Pass!")
        // }
        test("test3") {
            val lexer = new Lexer()
            CigridMain.option_map = Map("asm" -> true)
            lexer.reset(Source.fromFile("test2.c").buffered)
            lexer.enable_buffer()
            val parser     = new Parser(lexer)
            val semchecker = new SemanticChecker(true, true)
            val translator = new ASTToIRTranslator
            val codegen    = new CodeGenertor
            val stmtlist   = parser.parse()
            semchecker.check(stmtlist)
            translator.translate(stmtlist)
            // translator.module.functions.map(_._2).foreach(println(_))
            codegen.generate(translator.module)
            // println(stmtlist.map(_.toString() + '\n').reduce(_ + _))
            println("Test Pass!")
        }
    }
}
