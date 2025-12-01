from __future__ import annotations
import ply.lex as lex
import ply.yacc as yacc
import sys

# Analisador léxico

# Palavras reservadas
reserved = {
    'int':   'INT',
    'float': 'FLOAT',
    'char':  'CHAR',
    'if':    'IF',
    'else':  'ELSE',
    'for':   'FOR',
    'while': 'WHILE',
    'return':'RETURN',
    'void':  'VOID'
}

# Lista de tokens
tokens = [
    'ID', 'INT_CONST', 'FLOAT_CONST', 'CHAR_CONST', 'STRING',
    'PLUS', 'MINUS', 'TIMES', 'DIVIDE', 'MOD',
    'EQ', 'NEQ', 'LT', 'LE', 'GT', 'GE',
    'AND', 'OR', 'NOT',
    'ASSIGN',
    'LPAREN', 'RPAREN',
    'LBRACE', 'RBRACE',
    'SEMI', 'COMMA'
] + list(set(reserved.values()))

# Expressões regulares dos tokens simples
t_PLUS    = r'\+'
t_MINUS   = r'-'
t_TIMES   = r'\*'
t_DIVIDE  = r'/'
t_MOD     = r'%'

t_EQ      = r'=='
t_NEQ     = r'!='
t_LT      = r'<'
t_LE      = r'<='
t_GT      = r'>'
t_GE      = r'>='

t_AND     = r'&&'
t_OR      = r'\|\|'
t_NOT     = r'!'

t_ASSIGN  = r'='

t_LPAREN  = r'\('
t_RPAREN  = r'\)'
t_LBRACE  = r'\{'
t_RBRACE  = r'\}'

t_SEMI    = r';'
t_COMMA   = r','

# Ignora espaços, tabs e \r
t_ignore = ' \t\r'


# Comentários de linha e bloco
def t_COMMENT(t):
    r'//[^\n]*|/\*[\s\S]*?\*/'
    pass


# Literais: string
def t_STRING(t):
    r'"(\\.|[^"\\])*"'
    t.value = t.value[1:-1]
    return t


# Literais: char
def t_CHAR_CONST(t):
    r"'(\\.|[^'\\])'"
    t.value = t.value[1:-1]
    return t


# Literais: float
def t_FLOAT_CONST(t):
    r'(\d+\.\d*|\.\d+)([eE][+-]?\d+)?|\d+[eE][+-]?\d+'
    t.value = float(t.value)
    return t


# Literais: int
def t_INT_CONST(t):
    r'0|[1-9][0-9]*'
    t.value = int(t.value)
    return t


# Identificadores e palavras reservadas
def t_ID(t):
    r'[A-Za-z_][A-Za-z0-9_]*'
    t.type = reserved.get(t.value, 'ID')
    return t


# Contagem de linhas
def t_newline(t):
    r'\n+'
    t.lexer.lineno += len(t.value)


# Erro léxico
def t_error(t):
    print(f"[ERRO LÉXICO] Caractere inesperado '{t.value[0]}' na linha {t.lineno}")
    t.lexer.skip(1)


lexer = lex.lex()


# AST – Estruturas de dados

class Node:
    def __repr__(self):
        return self.__str__()


class Program(Node):
    def __init__(self, decls):
        self.decls = decls

    def __str__(self):
        return f"Program({self.decls})"


class FuncDef(Node):
    def __init__(self, rettype, name, params, body):
        self.rettype = rettype
        self.name = name
        self.params = params
        self.body = body

    def __str__(self):
        return f"FuncDef({self.rettype} {self.name}({self.params}) {self.body})"


class VarDecl(Node):
    def __init__(self, vtype, names):
        self.vtype = vtype
        self.names = names

    def __str__(self):
        return f"VarDecl({self.vtype} {self.names})"


class Block(Node):
    def __init__(self, stmts):
        self.stmts = stmts

    def __str__(self):
        return f"Block({self.stmts})"


class If(Node):
    def __init__(self, cond, then_stmt, else_stmt=None):
        self.cond = cond
        self.then_stmt = then_stmt
        self.else_stmt = else_stmt

    def __str__(self):
        return f"If({self.cond}, {self.then_stmt}, {self.else_stmt})"


class For(Node):
    def __init__(self, init, cond, step, body):
        self.init = init
        self.cond = cond
        self.step = step
        self.body = body

    def __str__(self):
        return f"For({self.init}; {self.cond}; {self.step} {self.body})"


class While(Node):
    def __init__(self, cond, body):
        self.cond = cond
        self.body = body

    def __str__(self):
        return f"While({self.cond} {self.body})"


class Return(Node):
    def __init__(self, expr):
        self.expr = expr

    def __str__(self):
        return f"Return({self.expr})"


class Assign(Node):
    def __init__(self, target, value):
        self.target = target
        self.value = value

    def __str__(self):
        return f"Assign({self.target} = {self.value})"


class BinaryOp(Node):
    def __init__(self, op, left, right):
        self.op = op
        self.left = left
        self.right = right

    def __str__(self):
        return f"({self.left} {self.op} {self.right})"


class UnaryOp(Node):
    def __init__(self, op, expr):
        self.op = op
        self.expr = expr

    def __str__(self):
        return f"({self.op}{self.expr})"


class Var(Node):
    def __init__(self, name):
        self.name = name

    def __str__(self):
        return self.name


class Literal(Node):
    def __init__(self, value):
        self.value = value

    def __str__(self):
        return repr(self.value)


class ExprStmt(Node):
    def __init__(self, expr):
        self.expr = expr

    def __str__(self):
        return f"ExprStmt({self.expr})"


# Analisador sintático (parser)

precedence = (
    ('left', 'OR'),
    ('left', 'AND'),
    ('left', 'EQ', 'NEQ'),
    ('left', 'LT', 'LE', 'GT', 'GE'),
    ('left', 'PLUS', 'MINUS'),
    ('left', 'TIMES', 'DIVIDE', 'MOD'),
    ('right', 'NOT'),
    ('right', 'UMINUS'),
)


def p_program(p):
    'program : external_decls'
    p[0] = Program(p[1])


def p_external_decls(p):
    '''external_decls : external_decls external_decl
                      | empty'''
    if len(p) == 3:
        if p[1] is None:
            p[0] = [p[2]]
        else:
            p[1].append(p[2])
            p[0] = p[1]
    else:
        p[0] = []


def p_external_decl(p):
    '''external_decl : func_def
                     | var_decl SEMI'''
    p[0] = p[1]


def p_func_def(p):
    'func_def : type_spec ID LPAREN param_list RPAREN block'
    p[0] = FuncDef(p[1], p[2], p[4], p[6])


def p_param_list(p):
    '''param_list : param_list COMMA param
                  | param
                  | empty'''
    if len(p) == 4:
        p[1].append(p[3])
        p[0] = p[1]
    elif len(p) == 2:
        p[0] = [] if p[1] is None else [p[1]]


def p_param(p):
    'param : type_spec ID'
    p[0] = (p[1], p[2])


def p_type_spec(p):
    '''type_spec : INT
                 | FLOAT
                 | CHAR
                 | VOID'''
    p[0] = p[1]


def p_var_decl(p):
    'var_decl : type_spec init_list'
    p[0] = VarDecl(p[1], p[2])


def p_init_list(p):
    '''init_list : init_list COMMA ID
                 | ID'''
    if len(p) == 4:
        p[1].append(p[3])
        p[0] = p[1]
    else:
        p[0] = [p[1]]


def p_block(p):
    'block : LBRACE stmt_list RBRACE'
    p[0] = Block(p[2])


def p_stmt_list(p):
    '''stmt_list : stmt_list stmt
                 | empty'''
    if len(p) == 3:
        if p[1] is None:
            p[0] = [p[2]]
        else:
            p[1].append(p[2])
            p[0] = p[1]
    else:
        p[0] = []


def p_stmt(p):
    '''stmt : expr_stmt
            | compound_stmt
            | selection_stmt
            | iteration_stmt
            | return_stmt
            | var_decl SEMI'''
    p[0] = p[1]


def p_compound_stmt(p):
    'compound_stmt : block'
    p[0] = p[1]


def p_expr_stmt(p):
    'expr_stmt : expression SEMI'
    p[0] = ExprStmt(p[1])


def p_selection_stmt(p):
    '''selection_stmt : IF LPAREN expression RPAREN stmt %prec OR
                      | IF LPAREN expression RPAREN stmt ELSE stmt'''
    if len(p) == 6:
        p[0] = If(p[3], p[5])
    else:
        p[0] = If(p[3], p[5], p[7])


def p_iteration_stmt(p):
    '''iteration_stmt : WHILE LPAREN expression RPAREN stmt
                      | FOR LPAREN for_init SEMI for_cond SEMI for_step RPAREN stmt'''
    if p.slice[1].type == 'WHILE':
        p[0] = While(p[3], p[5])
    else:
        p[0] = For(p[3], p[5], p[7], p[9])


def p_for_init(p):
    '''for_init : var_decl
                | expression
                | empty'''
    p[0] = p[1]


def p_for_cond(p):
    '''for_cond : expression
                | empty'''
    p[0] = p[1]


def p_for_step(p):
    '''for_step : expression
                | empty'''
    p[0] = p[1]


def p_return_stmt(p):
    'return_stmt : RETURN expression SEMI'
    p[0] = Return(p[2])


def p_expression(p):
    '''expression : assignment
                  | logical_or'''
    p[0] = p[1]


def p_assignment(p):
    'assignment : ID ASSIGN expression'
    p[0] = Assign(Var(p[1]), p[3])


def p_logical_or(p):
    'logical_or : logical_or OR logical_and'
    p[0] = BinaryOp('||', p[1], p[3])


def p_logical_or_single(p):
    'logical_or : logical_and'
    p[0] = p[1]


def p_logical_and(p):
    'logical_and : logical_and AND equality'
    p[0] = BinaryOp('&&', p[1], p[3])


def p_logical_and_single(p):
    'logical_and : equality'
    p[0] = p[1]


def p_equality(p):
    '''equality : equality EQ relational
                | equality NEQ relational'''
    p[0] = BinaryOp(p[2], p[1], p[3])


def p_equality_single(p):
    'equality : relational'
    p[0] = p[1]


def p_relational(p):
    '''relational : relational LT additive
                  | relational LE additive
                  | relational GT additive
                  | relational GE additive'''
    p[0] = BinaryOp(p[2], p[1], p[3])


def p_relational_single(p):
    'relational : additive'
    p[0] = p[1]


def p_additive(p):
    '''additive : additive PLUS term
                | additive MINUS term'''
    p[0] = BinaryOp(p[2], p[1], p[3])


def p_additive_single(p):
    'additive : term'
    p[0] = p[1]


def p_term(p):
    '''term : term TIMES factor
            | term DIVIDE factor
            | term MOD factor'''
    p[0] = BinaryOp(p[2], p[1], p[3])


def p_term_single(p):
    'term : factor'
    p[0] = p[1]


def p_factor_unary(p):
    '''factor : MINUS factor %prec UMINUS
              | NOT factor'''
    p[0] = UnaryOp(p[1], p[2])


def p_factor_primary(p):
    '''factor : LPAREN expression RPAREN
              | ID
              | INT_CONST
              | FLOAT_CONST
              | CHAR_CONST
              | STRING
              | func_call'''
    if len(p) == 4:
        p[0] = p[2]
    else:
        if p.slice[1].type == 'ID':
            p[0] = Var(p[1])
        elif isinstance(p[1], Node):
            p[0] = p[1]
        else:
            p[0] = Literal(p[1])


def p_func_call(p):
    'func_call : ID LPAREN arg_list RPAREN'
    p[0] = ("call", p[1], p[3])


def p_arg_list(p):
    '''arg_list : arg_list COMMA expression
                | expression
                | empty'''
    if len(p) == 4:
        p[1].append(p[3])
        p[0] = p[1]
    elif len(p) == 2:
        p[0] = [] if p[1] is None else [p[1]]


def p_empty(p):
    'empty :'
    p[0] = None


def p_error(p):
    if p:
        try:
            data = p.lexer.lexdata
            last_newline = data.rfind('\n', 0, p.lexpos)
            col = p.lexpos - last_newline
        except Exception:
            col = p.lexpos
        print(f"[ERRO SINTÁTICO] Token inesperado '{p.value}' (tipo {p.type}) na linha {p.lineno}, coluna {col}")
        parser.errok()
    else:
        print("[ERRO SINTÁTICO] Fim de arquivo inesperado")


parser = yacc.yacc(start='program')


# Testes

def run_lexer(source_code: str):
    lexer.input(source_code)
    tokens_list = []
    for tok in lexer:
        tokens_list.append((tok.type, tok.value, tok.lineno, tok.lexpos))
    return tokens_list


def run_parser(source_code: str):
    ast = parser.parse(source_code, lexer=lexer)
    return ast


def main():
    if len(sys.argv) > 1:
        filename = sys.argv[1]
    else:
        filename = "teste10.c"

    try:
        with open(filename, "r", encoding="utf-8") as f:
            source = f.read()
    except FileNotFoundError:
        print(f"Arquivo '{filename}' não encontrado.")
        sys.exit(1)

    print("Teste que está sendo realizado :")
    print(source)
    print()

    print("1) Lista de tokens (lexer) :")
    token_list = run_lexer(source)
    for ttype, tval, tline, tpos in token_list:
        print(f"Token(type={ttype:10s}, value={repr(tval):15s}, line={tline:3d}, pos={tpos:4d})")
    print()

    print("2) AST (Árvore de sintaxe abstrata) - representação intermediária :")
    ast = run_parser(source)
    if ast is not None:
        print(ast)
    else:
        print("Nenhuma AST gerada (ocorreram erros sintáticos).")


if __name__ == "__main__":
    main()
