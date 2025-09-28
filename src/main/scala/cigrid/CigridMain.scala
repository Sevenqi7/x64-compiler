package cigrid

import ast._

import scala.io.Source

import cigrid.ir.ASTToIRTranslator
import cigrid.backend.CodeGenertor

object CigridMain {
    var option_map: Map[String, Any] = null

    def filepath    = option_map.get("source_code").get.asInstanceOf[String]
    def pretty      = option_map.get("dumpast").isDefined
    def dumpir      = option_map.get("dumpir").isDefined
    def dumpasm     = option_map.get("dumpasm").isDefined
    def lineeeror   = option_map.get("lineerror").isDefined | dumpir | dumpasm | liveness
    def namecheck   = option_map.get("checkname").isDefined | dumpir | dumpasm | liveness
    def typecheck   = option_map.get("checktype").isDefined | dumpir | dumpasm | liveness
    def virtual_reg = option_map.get("virtual_reg").isDefined
    def liveness    = option_map.get("liveness").isDefined
    def intfgraph   = option_map.get("intfgraph").isDefined
    def regalloc    = option_map.get("regalloc").isDefined

    def usage = "Usage: cigrid [--pretty-print] [--line-error] ${YOUR_FILE_PATH}"
    def cigrid_arg_parse(map: Map[String, Any], arglist: List[String]): Map[String, Any] = {

        arglist match {
            case Nil                       => map
            case "-h" :: tail              => println(usage); sys.exit(1)
            case "--help" :: tail          => println(usage); sys.exit(1)
            case "--type-check" :: tail    => cigrid_arg_parse(map ++ Map("checktype" -> true), tail)
            case "--line-error" :: tail    => cigrid_arg_parse(map ++ Map("lineerror" -> true), tail)
            case "--name-analysis" :: tail => cigrid_arg_parse(map ++ Map("checkname" -> true), tail)
            case "--ir" :: tail            => cigrid_arg_parse(map ++ Map("dumpir" -> true), tail)
            case "--asm" :: tail           => cigrid_arg_parse(map ++ Map("dumpasm" -> true), tail)
            case "--regalloc" :: tail      => cigrid_arg_parse(map ++ Map("regalloc" -> true), tail)
            case "--liveness" :: tail      => cigrid_arg_parse(map ++ Map("liveness" -> true), tail)
            case "--pretty-print" :: tail  => cigrid_arg_parse(map ++ Map("dumpast" -> true), tail)
            case "--virtual-reg" :: tail   => cigrid_arg_parse(map ++ Map("virtual_reg" -> true), tail)
            case "--interference" :: tail  => cigrid_arg_parse(map ++ Map("intfgraph" -> true), tail)
            case filepath :: Nil           => map ++ Map("source_code" -> filepath)
            case option :: tail            =>
                println("Unknown option" + option)
                println(usage)
                sys.exit(1)
        }
    }

    @main def main(args: String*): Unit = {
        if (args.size < 1) {
            println(usage)
            sys.exit(1)
        }

        option_map = cigrid_arg_parse(Map(), args.toList)
        if (!option_map.get("source_code").isDefined) {
            println("missing path to file after flags")
            sys.exit(0)
        }

        val lexer = new Lexer()
        try {
            lexer.reset(Source.fromFile(filepath))
            lexer.enable_buffer()
            val parser     = new Parser(lexer)
            val semchecker = new SemanticChecker(namecheck, typecheck)
            val codegen    = new CodeGenertor
            val decllist   = parser.parse()
            if (namecheck | typecheck | dumpir | dumpasm | intfgraph | liveness)
                semchecker.check(decllist)
            if (pretty) {
                println(decllist.map('\n' + _.toString() + '\n').reduceOption(_ + _).getOrElse(""))
            }

            val translator = new ASTToIRTranslator
            translator.translate(decllist)
            ir.pass.CigridPass.mem2reg(translator.module)
            if (dumpir & !liveness & !intfgraph)
                translator.module.dump_ir()
            if (dumpasm | liveness | intfgraph) {
                codegen.generate(translator.module)
                if (!liveness & !intfgraph)
                    translator.module.dump_asm()
            }

            sys.exit(0)
        } catch {
            case e: LexicalException => {
                println(s"Lexical error: ${e.getMessage()}")
                if (lineeeror) Console.err.println(lexer.line)
                sys.exit(1)
            }
            case e: ParseException    => {
                println(s"Parser error: ${e.getMessage()}")
                if (lineeeror) Console.err.println(e.error_token.line)
                sys.exit(1)
            }
            case e: SemanticException => {
                println(s"Semantic error: ${e.getMessage()}")
                if (lineeeror) Console.err.println(e.errobj.source_line)
                sys.exit(2)
            }
        }
    }
}
