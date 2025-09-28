package cigrid.ast

import scala.collection.BufferedIterator
import scala.collection.mutable.StringBuilder
import scala.collection.mutable.Queue

import Lexer._
import TokenEnum._

class LexicalException(msg: String) extends Exception(msg)

object Lexer {

    def lexerror(msg: String)                  = throw new LexicalException(msg)
    def lexerrorif(cond: Boolean, msg: String) = if (cond) throw new LexicalException(msg)
    def is_int_val(s: String): Boolean = {
        val decimal = "^[+-]?[0-9]+$".r
        val hex     = "^[+-]?0[xX][0-9a-fA-F]+$".r
        s match {
            case decimal() => true
            case hex()     => true
            case _         => false
        }
    }

    def is_flt_val(s: String): Boolean = {
        val float = "^[+-]?[0-9]+\\.[0-9]+$".r
        float.matches(s)
    }

    def try_keyword(s: String): TokenEnum = {
        val keywords_map: Map[String, TokenEnum] = Map(
            "break"  -> TK_BREAK,
            "char"   -> TK_CHAR,
            "new"    -> TK_NEW,
            "delete" -> TK_DELETE,
            "else"   -> TK_ELSE,
            "extern" -> TK_EXTERN,
            "for"    -> TK_FOR,
            "if"     -> TK_IF,
            "int"    -> TK_INT,
            "void"   -> TK_VOID,
            "struct" -> TK_STRUCT,
            "while"  -> TK_WHILE,
            "return" -> TK_RETURN
        )
        keywords_map.getOrElse(s, TK_NONE)
    }
}

class Lexer() {
    var column = 1;
    var line   = 1;

    private val buffer = StringBuilder()
    private var input_stream: BufferedIterator[Char] = null
    private var cur:          Option[Char]           = None // current character
    private var buffer_en = false

    val costant_pool = Queue[Any]()

    def enable_buffer(): Unit = {
        buffer_en = true
    }

    def disable_buffer(): Unit = {
        buffer_en = false
    }

    def reset(input: Iterator[Char]): Unit = {
        input_stream = input.buffered
        cur          = if (input.hasNext) Some(input.next()) else None
        buffer_en    = false
        buffer.clear()
        column       = 1
        line         = 1
    }

    def next(step: Int = 1): Unit = {
        assert(input_stream != null, "input_stream should not be null when calling null()!")
        for (i <- 0 until step) {
            if (buffer_en) buffer.append(cur.get)
            if (input_stream.hasNext) {
                if (cur.get == '\n') {
                    line   = line + 1
                    column = 1
                } else column = column + 1
                cur           = Some(input_stream.next())
            } else cur = None
        }
    }

    // read next character if cur is in the String
    def nextif(set: String): Boolean = {
        cur.filter(set.contains) match {
            case Some(ch) =>
                next()
                true
            case _        =>
                false
        }
    }

    def nextif(ch: Char): Boolean = {
        cur match {
            case Some(ch) =>
                next()
                true
            case _        =>
                false
        }
    }

    // if next character is ch, return true
    def ifnext(ch: Char): Boolean = {
        input_stream.headOption.isDefined && input_stream.head == ch
    }

    def ifnext(set: String): Boolean = {
        input_stream.headOption.filter(set.contains(_)) match {
            case Some(ch) => true
            case _        => false
        }
    }

    def read_number(): TokenEnum = {
        nextif("+-")
        assert(cur.get.isDigit || cur.get == '.', s"cur$cur")
        if (cur.get == '0') {
            lexerrorif(ifnext("0123456789"), "A decimal number is not allowed to begen with '0' in cigrid")
            next()
            nextif("xX")
        }
        val valid_chs = (('0' to '9') ++ ('A' to 'F') ++ ('a' to 'f')).toList.appended('.')
        while (cur.isDefined && valid_chs.exists(_ == cur.get)) {
            next()
        }
        if (is_int_val(buffer.mkString)) TK_INTVAL
        else if (is_flt_val(buffer.toString())) TK_FLTVAL
        else lexerror("Wrong number format")
    }

    def check_escape(): Boolean = {
        assert(cur.get == '\\')
        disable_buffer()
        next()
        cur.filter("\\\'\"tn".contains) match {
            case Some(ch) if (ch == 't') => buffer.append('\t')
            case Some(ch) if (ch == 'n') => buffer.append('\n')
            case Some(ch)                => buffer.append(ch)
            case _                       =>
        }
        val ret = nextif("\\\'\"tn")
        enable_buffer()
        ret
    }

    def read_char(): TokenEnum = {
        lexerrorif(cur.get != '\'', "Expected opening \' for character constant")
        next()
        lexerrorif(cur.get == '\'', "Empty character constant")
        lexerrorif("\'\"\t\n".exists(cur.get == _), s"Invalid character value: ${cur.get.toInt}")
        if (cur.get == '\\') lexerrorif(!check_escape(), s"Unsupported/unknown escaped character ${cur.get}")
        else next()

        lexerrorif(cur.get != '\'', "Multi-character or unclosing character constant")
        next()
        TK_CHVAL
    }

    def read_string(): TokenEnum = {
        var ok = false
        assert(cur.get == '\"', "Expected opening \" for string literval")
        next()
        while (cur.isDefined && !ok) {
            ok = cur.get == '"'
            if (cur.get == '\\') lexerrorif(!check_escape(), s"Unsupported/unknown escaped character ${cur.get}")
            else {
                next()
                lexerrorif("\t\n".exists(_ == cur.get) && !ok, s"Invalid character value in string: ${cur.get.toInt}")
            }
        }
        lexerrorif(!ok, "Unclosing string literval")
        lexerrorif(!ok, "Unsupported/unknown escape character")
        TK_STRING
    }

    def read_symbol(): TokenEnum = {
        assert(cur.get == '_' || cur.get.isLetter)
        next()
        while (cur.isDefined && (cur.get.isLetterOrDigit || cur.get == '_')) next()
        val ret = try_keyword(buffer.toString())
        if (ret != TK_NONE) ret else TK_IDENT
    }

    def read_comment(): TokenEnum = {
        assert(cur.get == '/' || cur.get == '#')
        while (cur.isDefined && !is_newline(cur.get)) next()
        TK_COMMENT
    }

    def read_mlcomment(): TokenEnum = {
        assert(cur.get == '/')
        next()
        assert(cur.get == '*')
        var ok   = false
        var prev = '\u0000'
        while (!ok && cur.isDefined) {
            ok   = (prev == '*' && cur.get == '/')
            prev = cur.get
            next()
        }
        lexerrorif(!ok, "Unclosing multi-line comment")
        TK_MLCOMMENT
    }

    // format: off
    def lex_token(): Token = {
            // TODO: Escaped character
        while (cur.isDefined && cur.get.isWhitespace) next()
        buffer.clear()
        cur match {
            case Some(ch) if (ch.isDigit)               => return Token(read_number(), buffer.toString(), line);
            case Some('\"')                             => return Token(read_string(), buffer.toString(), line)
            case Some('\'')                             => return Token(read_char(), buffer.toString(), line)
            case Some(ch) if (ch == '_' || ch.isLetter) => return Token(read_symbol(), buffer.toString(), line)
            case Some('+') if(ifnext('+'))              => next(2); return Token(TK_INC, buffer.toString(), line)
            case Some('+')                              => next(); return Token(TK_ADD, buffer.toString(), line)
            case Some('-') if(ifnext('-'))              => next(2); return Token(TK_DEC, buffer.toString(), line)
            case Some('-')                              => next(); return Token(TK_SUB, buffer.toString(), line)
            case Some('*')                              => next(); return Token(TK_MUL, buffer.toString(), line)
            case Some('%')                              => next(); return Token(TK_MOD, buffer.toString(), line)
            case Some('#')                              => return Token(read_comment(), buffer.toString(), line) // ! <- to pass autograde
            case Some('/') if (ifnext('/'))             => return Token(read_comment(), buffer.toString(), line)
            case Some('/') if (ifnext('*'))             => return Token(read_mlcomment(), buffer.toString(), line)
            case Some('/')                              => next(); return Token(TK_DIV, buffer.toString(), line)
            case Some('=') if (ifnext('='))             => next(2); return Token(TK_EQ, buffer.toString(), line)
            case Some('=')                              => next(); return Token(TK_ASS, buffer.toString(), line)
            case Some('!') if (ifnext('='))             => next(2); return Token(TK_NE, buffer.toString(), line)
            case Some('!')                              => next(); return Token(TK_NOT, buffer.toString(), line)
            case Some('>') if (ifnext('='))             => next(2); return Token(TK_GE, buffer.toString(), line)
            case Some('>') if (ifnext('>'))             => next(2); return Token(TK_RSH, buffer.toString(), line)
            case Some('>')                              => next(); return Token(TK_GT, buffer.toString(), line)
            case Some('<') if (ifnext('='))             => next(2); return Token(TK_LE, buffer.toString(), line)
            case Some('<') if (ifnext('<'))             => next(2); return Token(TK_LSH, buffer.toString(), line)
            case Some('<')                              => next(); return Token(TK_LT, buffer.toString(), line)
            case Some('|') if (ifnext('|'))             => next(2); return Token(TK_LOR, buffer.toString(), line)
            case Some('|')                              => next(); return Token(TK_OR, buffer.toString(), line)
            case Some('&') if (ifnext('&'))             => next(2); return Token(TK_LAND, buffer.toString(), line)
            case Some('&')                              => next(); return Token(TK_AND, buffer.toString(), line)
            case Some('~')                              => next(); return Token(TK_INV, buffer.toString(), line)
            case Some('{')                              => next(); return Token(TK_LBRACE, buffer.toString(), line)
            case Some('}')                              => next(); return Token(TK_RBRACE, buffer.toString(), line)
            case Some('[')                              => next(); return Token(TK_LBRACKET, buffer.toString(), line)
            case Some(']')                              => next(); return Token(TK_RBRACKET, buffer.toString(), line)
            case Some('(')                              => next(); return Token(TK_LPAREN, buffer.toString(), line)
            case Some(')')                              => next(); return Token(TK_RPAREN, buffer.toString(), line)
            case Some(',')                              => next(); return Token(TK_COMMA, buffer.toString(), line)
            case Some('.')                              => next(); return Token(TK_DOT, buffer.toString(), line)
            case Some(';')                              => next(); return Token(TK_SEMICOLON, buffer.toString(), line)
            case None                                   => return Token(TK_NONE, "", line) // reach EOF
            case _ => lexerror("Unknown character. Maybe it's not a UTF-8 code")
        }
    }
    Token(TK_NONE, "", line)
    // format: on

    def lex_all(): List[Token] = {
        var ret = List[Token]()
        while (cur.isDefined) {
            val tk = lex_token()
            if (tk.id != TK_NONE) {
                ret = ret.appended(tk)
                println(ret.last._1)
            }
        }
        ret
    }

    def is_newline(ch: Char): Boolean = {
        ch == '\n'
    }

}
