package cigrid

object utils {
    def deref_escape(ch: Char): String = {
        ch match {
            case '\n' => "\\n"
            case '\t' => "\\t"
            case '\\' => "\\\\"
            case '\'' => "\\'"
            case '\"' => "\\\""
            case _    => s"$ch"
        }
    }

    def deref_escape(str: String): String = {
        str.map(deref_escape(_)).mkString
    }

    def is_escaped(ch: Char): Boolean = {
        ch match {
            case '\n' => true
            case '\t' => true
            case '\\' => true
            case '\'' => true
            case '\"' => true
            case _    => false
        }
    }
}
