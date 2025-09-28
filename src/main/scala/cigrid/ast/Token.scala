package cigrid.ast

import TokenEnum._

// Enumerate of Token types. 
enum TokenEnum  {
    case TK_NONE  //<! reserved token for lex
    case TK_ASS      
    case TK_ADD      
    case TK_SUB      
    case TK_MUL      
    case TK_DIV      
    case TK_MOD      
    case TK_LT       
    case TK_GT       
    case TK_OR       
    case TK_AND      
    case TK_XOR      
    case TK_LSH
    case TK_RSH      
    case TK_INV      
    case TK_NOT      
    case TK_LPAREN   
    case TK_RPAREN   
    case TK_LBRACKET 
    case TK_RBRACKET 
    case TK_LBRACE   
    case TK_RBRACE   
    case TK_COMMA    
    case TK_SEMICOLON
    case TK_VOID        //<! `void`
    case TK_INT         //<! `int`
    case TK_FLOAT       //<! `float`
    case TK_CHAR        //<! `char`
    case TK_STRUCT      //<! 'struct'
    case TK_CONST       //<! `const`
    case TK_STATIC      //<! `static`
    case TK_INLINE      //<! `inline`
    case TK_EXTERN      //<! `extern`
    case TK_IF          //<! `if`
    case TK_ELSE        //<! `else`
    case TK_FOR         //<! `for`
    case TK_DO          //<! `do`
    case TK_WHILE       //<! `while`
    case TK_SWITCH      //<! `switch`
    case TK_CASE        //<! `case`
    case TK_DEFAULT     //<! `default`
    case TK_BREAK       //<! `break`
    case TK_CONTINUE    //<! `continue`
    case TK_RETURN      //<! `return`
    case TK_NEW         //<! 'new'
    case TK_DELETE      //<! `delete`
    case TK_EQ          //<! `==`
    case TK_NE          //<! `!=`
    case TK_LE          //<! `<=`
    case TK_GE          //<! `>=`
    case TK_LOR         //<! `||`
    case TK_LAND        //<! `&&`
    case TK_SHL         //<! `<<`
    case TK_SHR         //<! `>>`
    case TK_INC         //<! '++'
    case TK_DEC         //<! '--'
    case TK_DOT         //<! '.'
    case TK_IDENT       //<! identifier
    case TK_INTVAL      //<! integer constant
    case TK_FLTVAL      //<! floating constant
    case TK_CHVAL       //<! character constant
    case TK_STRING      //<! string constant
    case TK_COMMENT     //<! single comment
    case TK_MLCOMMENT   //<! multi-line comment
    case TK_EOF         //<! end of input stream
}


case class Token(id: TokenEnum, detail: String, line: Int){
    override def equals(that: Any): Boolean = {
        that match {
            case tk : Token => this.id == tk.id
            case tk_enum: TokenEnum => this.id == tk_enum
            case _ => false
        }
    }
}