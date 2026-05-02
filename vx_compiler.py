""" VX Language Compiler v3.0 将 VX 源代码编译为跨平台的二进制中间文件 (.vxobj) """
import sys
import os
import time
import pickle
import struct
from dataclasses import dataclass
from typing import Dict, List, Any, Optional, Callable, Union, Set
from enum import Enum, auto

# ==================== 错误处理 ====================
class VXError(Exception):
    def __init__(self, msg: str, line: int = 0, col: int = 0, source: str = ""):
        self.msg = msg
        self.line = line
        self.col = col
        self.source = source
    def __str__(self):
        context = ""
        if self.source and self.line > 0:
            lines = self.source.split('\n')
            if 0 <= self.line - 1 < len(lines):
                context = f"\n {self.line} | {lines[self.line-1]}\n | {' ' * (self.col-1)}^"
        return f"VX Error [line {self.line}, col {self.col}]: {self.msg}{context}"

# ==================== 词法分析 ====================
class TokenType(Enum):
    IF = auto(); ELIF = auto(); ELSE = auto()
    FOR = auto(); WHILE = auto(); BREAK = auto(); CONTINUE = auto()
    FUNC = auto(); RETURN = auto(); OUT = auto()
    TRUE = auto(); FALSE = auto(); NIL = auto()
    AND = auto(); OR = auto(); NOT = auto(); IN = auto()
    IMPORT = auto(); AS = auto(); DIRS = auto()
    INT_T = auto(); FLOAT_T = auto(); DOUBLE_T = auto(); STRING_T = auto()
    VAR_T = auto(); BOOL_T = auto(); VOID_T = auto()
    STRUCT = auto(); CLASS = auto(); ENUM = auto(); UNION = auto()
    VECTOR = auto(); NEW = auto(); THIS = auto()
    PUBLIC = auto(); PRIVATE = auto(); PROTECTED = auto()
    EXTENDS = auto(); IMPLEMENTS = auto()
    INT = auto(); FLOAT = auto(); STRING = auto()
    IDENTIFIER = auto()
    PLUS = auto(); MINUS = auto(); STAR = auto(); SLASH = auto()
    PERCENT = auto(); POWER = auto()
    EQ = auto(); NE = auto(); LT = auto(); GT = auto()
    LE = auto(); GE = auto(); ASSIGN = auto()
    PLUS_ASSIGN = auto(); MINUS_ASSIGN = auto(); STAR_ASSIGN = auto()
    SLASH_ASSIGN = auto(); PERCENT_ASSIGN = auto(); POWER_ASSIGN = auto()
    AMPERSAND = auto()
    ARROW = auto()
    LPAREN = auto(); RPAREN = auto()
    LBRACKET = auto(); RBRACKET = auto()
    LBRACE = auto(); RBRACE = auto()
    COLON = auto(); SEMICOLON = auto()
    COMMA = auto(); DOT = auto()
    NEWLINE = auto(); INDENT = auto(); DEDENT = auto()
    EOF = auto()

KEYWORDS = {
    'if': TokenType.IF, 'else': TokenType.ELSE, 'elif': TokenType.ELIF,
    'for': TokenType.FOR, 'while': TokenType.WHILE, 'break': TokenType.BREAK,
    'continue': TokenType.CONTINUE, 'func': TokenType.FUNC, 'return': TokenType.RETURN,
    'true': TokenType.TRUE, 'false': TokenType.FALSE, 'nil': TokenType.NIL,
    'and': TokenType.AND, 'or': TokenType.OR, 'not': TokenType.NOT, 'in': TokenType.IN,
    'import': TokenType.IMPORT, 'as': TokenType.AS, 'dirs': TokenType.DIRS,
    'int': TokenType.INT_T, 'float': TokenType.FLOAT_T, 'double': TokenType.DOUBLE_T,
    'string': TokenType.STRING_T, 'var': TokenType.VAR_T, 'bool': TokenType.BOOL_T,
    'void': TokenType.VOID_T, 'struct': TokenType.STRUCT, 'class': TokenType.CLASS,
    'enum': TokenType.ENUM, 'union': TokenType.UNION, 'vector': TokenType.VECTOR,
    'new': TokenType.NEW, 'this': TokenType.THIS, 'public': TokenType.PUBLIC,
    'private': TokenType.PRIVATE, 'protected': TokenType.PROTECTED,
    'extends': TokenType.EXTENDS, 'implements': TokenType.IMPLEMENTS,
}

@dataclass
class Token:
    type: TokenType
    value: Any
    line: int
    col: int

class Lexer:
    def __init__(self, source: str):
        self.source = source
        self.pos = 0
        self.line = 1
        self.col = 1
        self.tokens: List[Token] = []
        self.indent_stack = [0]

    def error(self, msg: str):
        raise VXError(msg, self.line, self.col, self.source)

    def peek(self, offset=0):
        p = self.pos + offset
        return self.source[p] if p < len(self.source) else '\0'

    def advance(self):
        c = self.peek()
        self.pos += 1
        if c == '\n':
            self.line += 1
            self.col = 1
        else:
            self.col += 1
        return c

    def skip_whitespace(self):
        while self.peek() in ' \t\r\u3000':
            self.advance()

    def read_string(self, q):
        self.advance()
        res = []
        while self.peek() != q and self.peek() != '\0':
            if self.peek() == '\\':
                self.advance()
                e = self.advance()
                esc = {'n':'\n','t':'\t','r':'\r','"':'"',"'":"'",'\\':'\\'}
                res.append(esc.get(e,e))
            else:
                res.append(self.advance())
        if self.peek() != q: self.error("未闭合字符串")
        self.advance()
        return ''.join(res)

    def read_number(self):
        sl, sc = self.line, self.col
        s = []
        f = False
        while self.peek().isdigit(): s.append(self.advance())
        if self.peek() == '.' and self.peek(1).isdigit():
            f = True
            s.append(self.advance())
            while self.peek().isdigit(): s.append(self.advance())
        if self.peek() in 'eE':
            f = True
            s.append(self.advance())
            if self.peek() in '+-': s.append(self.advance())
            while self.peek().isdigit(): s.append(self.advance())
        v = float(''.join(s)) if f else int(''.join(s))
        return Token(TokenType.FLOAT if f else TokenType.INT, v, sl, sc)

    def read_identifier(self):
        sl, sc = self.line, self.col
        val = []
        while self.peek().isalnum() or self.peek() == '_' or '\u4e00' <= self.peek() <= '\u9fff':
            val.append(self.advance())
        k = ''.join(val)
        t = KEYWORDS.get(k, TokenType.IDENTIFIER)
        return Token(t, k, sl, sc)

    def handle_indent(self):
        # Skip any leading newlines first
        while self.peek() == '\n': 
            self.advance()
        if self.peek() == '\0': return
        
        # Don't process indent if no tokens yet (at start of file)
        if not self.tokens: return
        
        self.skip_whitespace()
        indent = 0
        while self.peek() in ' \u3000': indent +=1; self.advance()
        while self.peek() == '\t': indent +=4; self.advance()
        if self.peek() == '#':
            while self.peek() not in '\n\0': self.advance()
            # Recursively handle indent after comment
            self.handle_indent()
            return
        if indent > self.indent_stack[-1]:
            self.indent_stack.append(indent)
            self.tokens.append(Token(TokenType.INDENT, indent, self.line, self.col))
        elif indent < self.indent_stack[-1]:
            while indent < self.indent_stack[-1]:
                self.indent_stack.pop()
                self.tokens.append(Token(TokenType.DEDENT, None, self.line, self.col))
            if indent != self.indent_stack[-1]: self.error("缩进不匹配")

    def tokenize(self):
        while self.pos < len(self.source):
            self.skip_whitespace()
            sl, sc = self.line, self.col
            c = self.peek()
            if c in '\n\r':
                if c == '\r' and self.peek(1) == '\n': self.advance()
                self.tokens.append(Token(TokenType.NEWLINE, None, sl, sc))
                self.advance()
                self.handle_indent()
                continue
            if c == '#':
                while self.peek() not in '\n\0': self.advance()
                continue
            if c in '"\'':
                self.tokens.append(Token(TokenType.STRING, self.read_string(c), sl, sc))
                continue
            if c.isdigit():
                self.tokens.append(self.read_number())
                continue
            if c.isalpha() or c == '_' or '\u4e00' <= c <= '\u9fff':
                self.tokens.append(self.read_identifier())
                continue
            n = self.peek(1)
            ok = True
            if c == '=' and n == '=': self.advance();self.advance();self.tokens.append(Token(TokenType.EQ,'==',sl,sc))
            elif c == '!' and n == '=': self.advance();self.advance();self.tokens.append(Token(TokenType.NE,'!=',sl,sc))
            elif c == '<' and n == '=': self.advance();self.advance();self.tokens.append(Token(TokenType.LE,'<=',sl,sc))
            elif c == '>' and n == '=': self.advance();self.advance();self.tokens.append(Token(TokenType.GE,'>=',sl,sc))
            elif c == '+' and n == '=': self.advance();self.advance();self.tokens.append(Token(TokenType.PLUS_ASSIGN,'+=',sl,sc))
            elif c == '-' and n == '=': self.advance();self.advance();self.tokens.append(Token(TokenType.MINUS_ASSIGN,'-=',sl,sc))
            elif c == '*' and n == '=': self.advance();self.advance();self.tokens.append(Token(TokenType.STAR_ASSIGN,'*=',sl,sc))
            elif c == '/' and n == '=': self.advance();self.advance();self.tokens.append(Token(TokenType.SLASH_ASSIGN,'/=',sl,sc))
            elif c == '%' and n == '=': self.advance();self.advance();self.tokens.append(Token(TokenType.PERCENT_ASSIGN,'%=',sl,sc))
            elif c == '^' and n == '=': self.advance();self.advance();self.tokens.append(Token(TokenType.POWER_ASSIGN,'^=',sl,sc))
            elif c == '-' and n == '>': self.advance();self.advance();self.tokens.append(Token(TokenType.ARROW,'->',sl,sc))
            elif c == '&' and n == '&': self.advance();self.advance();self.tokens.append(Token(TokenType.AND,'&&',sl,sc))
            elif c == '|' and n == '|': self.advance();self.advance();self.tokens.append(Token(TokenType.OR,'||',sl,sc))
            else: ok = False
            if ok: continue
            m = {
                '+':TokenType.PLUS,'-':TokenType.MINUS,'*':TokenType.STAR,'/':TokenType.SLASH,
                '%':TokenType.PERCENT,'^':TokenType.POWER,'<':TokenType.LT,'>':TokenType.GT,
                '=':TokenType.ASSIGN,'!':TokenType.NOT,'&':TokenType.AMPERSAND,
                '(':TokenType.LPAREN,')':TokenType.RPAREN,'[':TokenType.LBRACKET,']':TokenType.RBRACKET,
                '{':TokenType.LBRACE,'}':TokenType.RBRACE,':':TokenType.COLON,';':TokenType.SEMICOLON,
                ',':TokenType.COMMA,'.':TokenType.DOT
            }
            if c in m:
                self.advance()
                self.tokens.append(Token(m[c],c,sl,sc))
                continue
            if c != '\0': self.error(f"非法字符：{c}")
        while len(self.indent_stack) > 1:
            self.indent_stack.pop()
            self.tokens.append(Token(TokenType.DEDENT, None, self.line, self.col))
        self.tokens.append(Token(TokenType.EOF, None, self.line, self.col))
        return self.tokens

# ==================== AST ====================
@dataclass
class IntLiteral: value:int; line:int; col:int
@dataclass
class FloatLiteral: value:float; line:int; col:int
@dataclass
class StringLiteral: value:str; line:int; col:int
@dataclass
class BoolLiteral: value:bool; line:int; col:int
@dataclass
class NilLiteral: line:int; col:int
@dataclass
class Identifier: name:str; line:int; col:int
@dataclass
class ArrayLiteral: elements:List[Any]; line:int; col:int
@dataclass
class MapLiteral: pairs:List[tuple]; line:int; col:int
@dataclass
class AddressOf: operand:Any; line:int; col:int
@dataclass
class Deref: operand:Any; line:int; col:int
@dataclass
class PointerMember: obj:Any; member:str; line:int; col:int
@dataclass
class TypeExpr: name:str; type_args:List[Any]; line:int; col:int
@dataclass
class BinaryOp: op:str; left:Any; right:Any; line:int; col:int
@dataclass
class UnaryOp: op:str; operand:Any; line:int; col:int
@dataclass
class VarDecl: name:str; type_hint:Optional[Any]; value:Any; is_const:bool; line:int; col:int
@dataclass
class Assign: name:str; op:str; value:Any; line:int; col:int
@dataclass
class IndexAccess: obj:Any; index:Any; line:int; col:int
@dataclass
class PropertyAccess: obj:Any; prop:str; line:int; col:int
@dataclass
class IfStmt: condition:Any; then_body:List[Any]; elif_branches:List[tuple]; else_body:Optional[List[Any]]; line:int; col:int
@dataclass
class WhileStmt: condition:Any; body:List[Any]; line:int; col:int
@dataclass
class ForStmt: var:str; iterable:Any; body:List[Any]; line:int; col:int
@dataclass
class BreakStmt: line:int; col:int
@dataclass
class ContinueStmt: line:int; col:int
@dataclass
class FuncDecl: name:str; params:List[tuple]; return_type:Optional[str]; body:List[Any]; line:int; col:int
@dataclass
class ReturnStmt: value:Optional[Any]; line:int; col:int
@dataclass
class CallExpr: callee:Any; args:List[Any]; line:int; col:int
@dataclass
class StructDecl: name:str; fields:List[tuple]; methods:List[Any]; line:int; col:int
@dataclass
class ClassDecl: name:str; fields:List[tuple]; methods:List[Any]; parent:Optional[str]; interfaces:List[str]; line:int; col:int
@dataclass
class EnumDecl: name:str; values:List[tuple]; line:int; col:int
@dataclass
class UnionDecl: name:str; fields:List[tuple]; line:int; col:int
@dataclass
class VectorLiteral: type_arg:Any; elements:List[Any]; line:int; col:int
@dataclass
class NewExpr: type_name:str; type_args:List[Any]; args:List[Any]; line:int; col:int
@dataclass
class Block: statements:List[Any]; line:int; col:int
@dataclass
class ExprStmt: expr:Any; line:int; col:int
@dataclass
class ImportStmt: name:str; alias:Optional[str]; dirs:Optional[str]; line:int; col:int

# ==================== 语法分析 ====================
class Parser:
    def __init__(self, tokens, source):
        self.tokens = tokens
        self.source = source
        self.pos = 0
    def error(self, msg):
        t = self.current()
        raise VXError(msg, t.line, t.col, self.source)
    def current(self):
        return self.tokens[self.pos] if self.pos < len(self.tokens) else self.tokens[-1]
    def peek(self, o=0):
        i = self.pos + o
        return self.tokens[i] if i < len(self.tokens) else self.tokens[-1]
    def advance(self):
        if self.pos < len(self.tokens): 
            t = self.tokens[self.pos]
            self.pos += 1
            return t
        return self.tokens[-1]
    def expect(self, t, m=None):
        if self.current().type != t: self.error(m or f"期望 {t.name}")
        return self.advance()
    def match(self, *ts):
        return self.current().type in ts
    def skip_newlines(self):
        while self.match(TokenType.NEWLINE): self.advance()
    def parse_expression(self): return self.parse_assignment()
    def parse_assignment(self):
        e = self.parse_or()
        if self.match(TokenType.ASSIGN, TokenType.PLUS_ASSIGN, TokenType.MINUS_ASSIGN, TokenType.STAR_ASSIGN, TokenType.SLASH_ASSIGN, TokenType.PERCENT_ASSIGN, TokenType.POWER_ASSIGN):
            if not isinstance(e,(Identifier,IndexAccess,PropertyAccess)): self.error("赋值目标必须是变量/索引/属性")
            op = self.advance().value
            r = self.parse_assignment()
            return Assign(e.name if isinstance(e,Identifier) else str(e), op, r, e.line, e.col)
        return e
    def parse_or(self):
        l = self.parse_and()
        while self.match(TokenType.OR):
            op = self.advance().value
            l = BinaryOp(op, l, self.parse_and(), l.line, l.col)
        return l
    def parse_and(self):
        l = self.parse_equality()
        while self.match(TokenType.AND):
            op = self.advance().value
            l = BinaryOp(op, l, self.parse_equality(), l.line, l.col)
        return l
    def parse_equality(self):
        l = self.parse_comparison()
        while self.match(TokenType.EQ, TokenType.NE):
            op = self.advance().value
            l = BinaryOp(op, l, self.parse_comparison(), l.line, l.col)
        return l
    def parse_comparison(self):
        l = self.parse_additive()
        while self.match(TokenType.LT, TokenType.GT, TokenType.LE, TokenType.GE):
            op = self.advance().value
            l = BinaryOp(op, l, self.parse_additive(), l.line, l.col)
        return l
    def parse_additive(self):
        l = self.parse_multiplicative()
        while self.match(TokenType.PLUS, TokenType.MINUS):
            op = self.advance().value
            l = BinaryOp(op, l, self.parse_multiplicative(), l.line, l.col)
        return l
    def parse_multiplicative(self):
        l = self.parse_power()
        while self.match(TokenType.STAR, TokenType.SLASH, TokenType.PERCENT):
            op = self.advance().value
            l = BinaryOp(op, l, self.parse_power(), l.line, l.col)
        return l
    def parse_power(self):
        l = self.parse_unary()
        if self.match(TokenType.POWER):
            op = self.advance().value
            return BinaryOp(op, l, self.parse_power(), l.line, l.col)
        return l
    def parse_unary(self):
        l,c = self.current().line, self.current().col
        if self.match(TokenType.AMPERSAND): self.advance(); return AddressOf(self.parse_unary(), l,c)
        if self.match(TokenType.STAR): self.advance(); return Deref(self.parse_unary(), l,c)
        if self.match(TokenType.MINUS, TokenType.NOT):
            op = self.advance().value
            return UnaryOp(op, self.parse_unary(), l,c)
        return self.parse_postfix()
    def parse_postfix(self):
        e = self.parse_primary()
        while True:
            if self.match(TokenType.LPAREN): e = self.parse_call(e)
            elif self.match(TokenType.LBRACKET): e = self.parse_index(e)
            elif self.match(TokenType.DOT):
                self.advance(); p = self.expect(TokenType.IDENTIFIER); e = PropertyAccess(e,p.value,e.line,e.col)
            elif self.match(TokenType.ARROW):
                self.advance(); m = self.expect(TokenType.IDENTIFIER); e = PointerMember(e,m.value,e.line,e.col)
            else: break
        return e
    def parse_call(self, e):
        l,c = self.current().line, self.current().col
        self.advance()
        a = []
        if not self.match(TokenType.RPAREN):
            a.append(self.parse_expression())
            while self.match(TokenType.COMMA): self.advance(); a.append(self.parse_expression())
        self.expect(TokenType.RPAREN)
        return CallExpr(e,a,l,c)
    def parse_index(self, e):
        l,c = self.current().line, self.current().col
        self.advance()
        i = self.parse_expression()
        self.expect(TokenType.RBRACKET)
        return IndexAccess(e,i,l,c)
    def parse_primary(self):
        t = self.current()
        if self.match(TokenType.INT): self.advance(); return IntLiteral(t.value,t.line,t.col)
        if self.match(TokenType.FLOAT): self.advance(); return FloatLiteral(t.value,t.line,t.col)
        if self.match(TokenType.STRING): self.advance(); return StringLiteral(t.value,t.line,t.col)
        if self.match(TokenType.TRUE,TokenType.FALSE): self.advance(); return BoolLiteral(t.type==TokenType.TRUE,t.line,t.col)
        if self.match(TokenType.NIL): self.advance(); return NilLiteral(t.line,t.col)
        if self.match(TokenType.THIS): self.advance(); return Identifier("this",t.line,t.col)
        if self.match(TokenType.NEW): return self.parse_new_expr()
        if self.match(TokenType.VECTOR): return self.parse_vector_literal()
        # 修复：允许 'in' 关键字作为标识符使用 (例如作为函数名 in())
        if self.match(TokenType.IN): 
            self.advance()
            return Identifier(t.value, t.line, t.col)
        if self.match(TokenType.IDENTIFIER): self.advance(); return Identifier(t.value,t.line,t.col)
        if self.match(TokenType.LBRACKET): return self.parse_array()
        if self.match(TokenType.LBRACE): return self.parse_map()
        if self.match(TokenType.LPAREN):
            self.advance(); e=self.parse_expression(); self.expect(TokenType.RPAREN); return e
        self.error(f"意外 token: {t.type.name}")
    def parse_new_expr(self):
        t=self.advance(); l,c=t.line,t.col
        tn=self.expect(TokenType.IDENTIFIER).value
        ta=[]
        if self.match(TokenType.LT):
            self.advance(); ta.append(self.parse_type())
            while self.match(TokenType.COMMA): self.advance(); ta.append(self.parse_type())
            self.expect(TokenType.GT)
        a=[]
        if self.match(TokenType.LPAREN):
            self.advance()
            if not self.match(TokenType.RPAREN):
                a.append(self.parse_expression())
                while self.match(TokenType.COMMA): self.advance(); a.append(self.parse_expression())
            self.expect(TokenType.RPAREN)
        return NewExpr(tn,ta,a,l,c)
    def parse_vector_literal(self):
        t=self.advance(); l,c=t.line,t.col
        ta=None
        if self.match(TokenType.LT): self.advance(); ta=self.parse_type(); self.expect(TokenType.GT)
        self.expect(TokenType.LBRACE)
        e=[]
        if not self.match(TokenType.RBRACE):
            e.append(self.parse_expression())
            while self.match(TokenType.COMMA): self.advance(); e.append(self.parse_expression())
        self.expect(TokenType.RBRACE)
        return VectorLiteral(ta,e,l,c)
    def parse_array(self):
        l,c=self.current().line,self.current().col
        self.advance(); e=[]
        if not self.match(TokenType.RBRACKET):
            e.append(self.parse_expression())
            while self.match(TokenType.COMMA): self.advance(); e.append(self.parse_expression())
        self.expect(TokenType.RBRACKET)
        return ArrayLiteral(e,l,c)
    def parse_map(self):
        l,c=self.current().line,self.current().col
        self.advance(); p=[]
        if not self.match(TokenType.RBRACE):
            k=self.parse_expression(); self.expect(TokenType.COLON); v=self.parse_expression(); p.append((k,v))
            while self.match(TokenType.COMMA):
                self.advance(); k=self.parse_expression(); self.expect(TokenType.COLON); v=self.parse_expression(); p.append((k,v))
        self.expect(TokenType.RBRACE)
        return MapLiteral(p,l,c)
    def parse_type(self):
        l,c=self.current().line,self.current().col
        if self.match(TokenType.INT_T,TokenType.FLOAT_T,TokenType.DOUBLE_T,TokenType.STRING_T,TokenType.BOOL_T,TokenType.VAR_T,TokenType.VOID_T):
            t=self.advance()
            nm={"INT_T":"int","FLOAT_T":"float","DOUBLE_T":"double","STRING_T":"string","VAR_T":"var","BOOL_T":"bool","VOID_T":"void"}[t.type.name]
            ta=[]
            if self.match(TokenType.LT):
                self.advance(); ta.append(self.parse_type())
                while self.match(TokenType.COMMA): self.advance(); ta.append(self.parse_type())
                self.expect(TokenType.GT)
            return TypeExpr(nm,ta,l,c)
        if self.match(TokenType.VECTOR):
            self.advance(); ta=[]
            if self.match(TokenType.LT): self.advance(); ta.append(self.parse_type()); self.expect(TokenType.GT)
            return TypeExpr("vector",ta,l,c)
        if self.match(TokenType.IDENTIFIER):
            nm=self.advance().value; ta=[]
            if self.match(TokenType.LT):
                self.advance(); ta.append(self.parse_type())
                while self.match(TokenType.COMMA): self.advance(); ta.append(self.parse_type())
                self.expect(TokenType.GT)
            return TypeExpr(nm,ta,l,c)
        self.error("期望类型")
    def parse_statement(self):
        self.skip_newlines()
        if self.match(TokenType.STRUCT): return self.parse_struct_decl()
        if self.match(TokenType.CLASS): return self.parse_class_decl()
        if self.match(TokenType.ENUM): return self.parse_enum_decl()
        if self.match(TokenType.UNION): return self.parse_union_decl()
        if self.match(TokenType.INT_T,TokenType.FLOAT_T,TokenType.DOUBLE_T,TokenType.STRING_T,TokenType.VAR_T,TokenType.BOOL_T,TokenType.VOID_T,TokenType.VECTOR):
            return self.parse_var_decl()
        if self.match(TokenType.IDENTIFIER) and self.peek(1).type in (TokenType.IDENTIFIER, TokenType.ASSIGN):
            # Check if this is a type-less variable declaration (e.g., "x = 10")
            next_tok = self.peek(1)
            if next_tok.type == TokenType.ASSIGN:
                # Look ahead to find if there's a type before the identifier
                # For now, treat "name = value" as assignment, not declaration
                pass
            elif next_tok.type == TokenType.IDENTIFIER:
                return self.parse_var_decl()
        if self.match(TokenType.IMPORT): return self.parse_import_stmt()
        if self.match(TokenType.FUNC): return self.parse_func_decl()
        if self.match(TokenType.IF): return self.parse_if_stmt()
        if self.match(TokenType.WHILE): return self.parse_while_stmt()
        if self.match(TokenType.FOR): return self.parse_for_stmt()
        if self.match(TokenType.RETURN): return self.parse_return_stmt()
        if self.match(TokenType.BREAK): t=self.advance(); return BreakStmt(t.line,t.col)
        if self.match(TokenType.CONTINUE): t=self.advance(); return ContinueStmt(t.line,t.col)
        e=self.parse_expression()
        return ExprStmt(e,e.line,e.col)
    def parse_struct_decl(self):
        t=self.advance(); l,c=t.line,t.col
        n=self.expect(TokenType.IDENTIFIER).value
        self.expect(TokenType.COLON)
        self.skip_newlines()
        f,m=[],[]
        self.expect(TokenType.INDENT)
        while not self.match(TokenType.DEDENT,TokenType.EOF):
            self.skip_newlines()
            if self.match(TokenType.FUNC): m.append(self.parse_func_decl())
            else: f.append((self.parse_type(), self.expect(TokenType.IDENTIFIER).value))
        self.expect(TokenType.DEDENT)
        return StructDecl(n,f,m,l,c)
    def parse_class_decl(self):
        t=self.advance(); l,c=t.line,t.col
        n=self.expect(TokenType.IDENTIFIER).value
        p,ii=None,[]
        if self.match(TokenType.EXTENDS): self.advance(); p=self.expect(TokenType.IDENTIFIER).value
        if self.match(TokenType.IMPLEMENTS):
            self.advance(); ii.append(self.expect(TokenType.IDENTIFIER).value)
            while self.match(TokenType.COMMA): self.advance(); ii.append(self.expect(TokenType.IDENTIFIER).value)
        self.expect(TokenType.COLON); self.skip_newlines(); self.expect(TokenType.INDENT)
        f,m=[],[]
        while not self.match(TokenType.DEDENT,TokenType.EOF):
            self.skip_newlines()
            acc="public"
            if self.match(TokenType.PUBLIC): self.advance()
            elif self.match(TokenType.PRIVATE): self.advance(); acc="private"
            elif self.match(TokenType.PROTECTED): self.advance(); acc="protected"
            if self.match(TokenType.FUNC): m.append(self.parse_func_decl())
            else: f.append((self.parse_type(), self.expect(TokenType.IDENTIFIER).value, acc))
        self.expect(TokenType.DEDENT)
        return ClassDecl(n,f,m,p,ii,l,c)
    def parse_enum_decl(self):
        t=self.advance(); l,c=t.line,t.col
        n=self.expect(TokenType.IDENTIFIER).value
        self.expect(TokenType.COLON); self.skip_newlines(); self.expect(TokenType.INDENT)
        v,auto=[],0
        while not self.match(TokenType.DEDENT,TokenType.EOF):
            self.skip_newlines()
            vn=self.expect(TokenType.IDENTIFIER).value
            vv=auto
            if self.match(TokenType.ASSIGN): self.advance(); vv=self.expect(TokenType.INT).value
            v.append((vn,vv)); auto=vv+1
        self.expect(TokenType.DEDENT)
        return EnumDecl(n,v,l,c)
    def parse_union_decl(self):
        t=self.advance(); l,c=t.line,t.col
        n=self.expect(TokenType.IDENTIFIER).value
        self.expect(TokenType.COLON); self.skip_newlines(); self.expect(TokenType.INDENT)
        f=[]
        while not self.match(TokenType.DEDENT,TokenType.EOF):
            f.append((self.parse_type(), self.expect(TokenType.IDENTIFIER).value))
        self.expect(TokenType.DEDENT)
        return UnionDecl(n,f,l,c)
    def parse_var_decl(self):
        th=self.parse_type(); l,c=th.line,th.col
        while self.match(TokenType.STAR): self.advance(); th=TypeExpr("pointer",[th],l,c)
        nm=self.expect(TokenType.IDENTIFIER).value
        v=NilLiteral(l,c)
        if self.match(TokenType.ASSIGN): self.advance(); v=self.parse_expression()
        return VarDecl(nm,th,v,False,l,c)
    def parse_func_decl(self):
        t=self.advance(); l,c=t.line,t.col
        n=self.expect(TokenType.IDENTIFIER).value
        self.expect(TokenType.LPAREN); p=[]
        if not self.match(TokenType.RPAREN):
            pt=self.expect(TokenType.INT_T,TokenType.FLOAT_T,TokenType.STRING_T,TokenType.BOOL_T,TokenType.VAR_T).type.name
            pn=self.expect(TokenType.IDENTIFIER).value
            p.append((pn,pt))
            while self.match(TokenType.COMMA):
                self.advance()
                pt=self.expect(TokenType.INT_T,TokenType.FLOAT_T,TokenType.STRING_T,TokenType.BOOL_T,TokenType.VAR_T).type.name
                pn=self.expect(TokenType.IDENTIFIER).value
                p.append((pn,pt))
        self.expect(TokenType.RPAREN)
        rt=None
        if self.match(TokenType.ARROW): self.advance(); rt=self.expect(TokenType.IDENTIFIER).value
        b=self.parse_block()
        return FuncDecl(n,p,rt,b,l,c)
    def parse_if_stmt(self):
        t=self.advance(); l,c=t.line,t.col
        cond=self.parse_expression()
        body=self.parse_block()
        elifs=[]
        # 修复：在检查 ELIF/ELSE 之前跳过换行符，以支持单行 if 体后的 elif/else
        self.skip_newlines()
        while self.match(TokenType.ELIF):
            self.advance(); ec=self.parse_expression(); eb=self.parse_block(); elifs.append((ec,eb))
            self.skip_newlines()
        ebody=None
        if self.match(TokenType.ELSE): 
            self.advance()
            self.skip_newlines()
            ebody=self.parse_block()
        return IfStmt(cond,body,elifs,ebody,l,c)
    def parse_for_stmt(self):
        t=self.advance(); l,c=t.line,t.col
        var=self.expect(TokenType.IDENTIFIER).value
        self.expect(TokenType.IN)
        it=self.parse_expression()
        body=self.parse_block()
        return ForStmt(var,it,body,l,c)
    def parse_while_stmt(self):
        t=self.advance(); l,c=t.line,t.col
        cond=self.parse_expression()
        body=self.parse_block()
        return WhileStmt(cond,body,l,c)
    def parse_return_stmt(self):
        t=self.advance(); l,c=t.line,t.col
        v=None
        if not self.match(TokenType.NEWLINE,TokenType.DEDENT,TokenType.EOF):
            v=self.parse_expression()
        return ReturnStmt(v,l,c)
    def parse_import_stmt(self):
        t=self.advance(); l,c=t.line,t.col
        nm=self.expect(TokenType.IDENTIFIER).value
        al,di=None,None
        while self.match(TokenType.AS,TokenType.DIRS):
            if self.match(TokenType.AS): self.advance(); al=self.expect(TokenType.IDENTIFIER).value
            else: self.advance(); di=self.expect(TokenType.STRING).value
        return ImportStmt(nm,al,di,l,c)
    def parse_block(self):
        st=[]
        self.skip_newlines()
        if self.match(TokenType.COLON):
            self.advance(); self.skip_newlines()
            if not self.match(TokenType.INDENT):
                st.append(self.parse_statement()); return st
            self.advance()
            while not self.match(TokenType.DEDENT,TokenType.EOF):
                self.skip_newlines()
                st.append(self.parse_statement())
            self.expect(TokenType.DEDENT)
        return st
    def parse(self):
        st=[]
        while not self.match(TokenType.EOF):
            self.skip_newlines()
            st.append(self.parse_statement())
        return st

# ==================== 字节码 ====================
class OpCode(Enum):
    LOAD_CONST = auto(); LOAD_NIL = auto(); LOAD_TRUE = auto(); LOAD_FALSE = auto()
    LOAD_VAR = auto(); STORE_VAR = auto(); DEFINE_VAR = auto()
    CALL = auto(); RETURN = auto(); MAKE_FUNCTION = auto()
    JUMP = auto(); JUMP_IF_FALSE = auto(); JUMP_IF_TRUE = auto()
    BREAK = auto(); CONTINUE = auto()
    BINARY_ADD = auto(); BINARY_SUB = auto(); BINARY_MUL = auto(); BINARY_DIV = auto()
    BINARY_MOD = auto(); BINARY_POW = auto(); BINARY_EQ = auto(); BINARY_NE = auto()
    BINARY_LT = auto(); BINARY_GT = auto(); BINARY_LE = auto(); BINARY_GE = auto()
    BINARY_AND = auto(); BINARY_OR = auto()
    UNARY_NEG = auto(); UNARY_NOT = auto()
    MAKE_STRUCT = auto(); MAKE_CLASS = auto(); MAKE_ENUM = auto(); MAKE_UNION = auto()
    LOAD_FIELD = auto(); STORE_FIELD = auto()
    MAKE_ARRAY = auto(); MAKE_MAP = auto(); INDEX_GET = auto(); INDEX_SET = auto()
    PROPERTY_GET = auto(); PROPERTY_SET = auto()
    ADDRESS_OF = auto(); DEREF = auto(); POINTER_MEMBER = auto()
    IMPORT = auto(); NEW = auto(); HALT = auto()

    # ==================== VPM 必需系统接口 ====================
    SYS_ARGV = auto()        # 命令行参数
    SYSTEM = auto()          # 执行命令
    FILE_READ = auto()       # 读文件
    FILE_WRITE = auto()      # 写文件
    FILE_EXISTS = auto()     # 文件存在

@dataclass
class Instruction: op:OpCode; arg:Any=None
@dataclass
class BytecodeFunction: name:str; instructions:List[Instruction]; constants:List[Any]; num_params:int; has_return:bool
@dataclass
class CompiledModule: functions:List[BytecodeFunction]; constants:List[Any]; imports:List[ImportStmt]; structs:List[StructDecl]; classes:List[ClassDecl]; enums:List[EnumDecl]; unions:List[UnionDecl]; source_file:str

# ==================== 编译器 ====================
class Compiler:
    def __init__(self, source_dir=""):
        self.source_dir = source_dir
        self.constants = []
        self.cmap = {}
        self.instructions = []
        self.functions = []
        self.loop_stack = []
    def add_const(self, v):
        if v in self.cmap: return self.cmap[v]
        i = len(self.constants)
        self.constants.append(v)
        self.cmap[v] = i
        return i
    def emit(self, op, arg=None):
        self.instructions.append(Instruction(op, arg))
    def patch(self, pos, tgt):
        self.instructions[pos].arg = tgt

    def compile_expr(self, e):
        if isinstance(e, IntLiteral): self.emit(OpCode.LOAD_CONST, self.add_const(e.value))
        elif isinstance(e, FloatLiteral): self.emit(OpCode.LOAD_CONST, self.add_const(e.value))
        elif isinstance(e, StringLiteral): self.emit(OpCode.LOAD_CONST, self.add_const(e.value))
        elif isinstance(e, BoolLiteral): self.emit(OpCode.LOAD_TRUE if e.value else OpCode.LOAD_FALSE)
        elif isinstance(e, NilLiteral): self.emit(OpCode.LOAD_NIL)
        elif isinstance(e, Identifier):
            # === 内置系统模块 ===
            if e.name == "sys_argv": self.emit(OpCode.SYS_ARGV)
            elif e.name == "os_system": self.emit(OpCode.SYSTEM)
            elif e.name == "file_read": self.emit(OpCode.FILE_READ)
            elif e.name == "file_write": self.emit(OpCode.FILE_WRITE)
            elif e.name == "file_exists": self.emit(OpCode.FILE_EXISTS)
            else: self.emit(OpCode.LOAD_VAR, e.name)
        elif isinstance(e, BinaryOp):
            mp = {
                '+':OpCode.BINARY_ADD,'-':OpCode.BINARY_SUB,'*':OpCode.BINARY_MUL,'/':OpCode.BINARY_DIV,
                '%':OpCode.BINARY_MOD,'^':OpCode.BINARY_POW,'==':OpCode.BINARY_EQ,'!=':OpCode.BINARY_NE,
                '<':OpCode.BINARY_LT,'>':OpCode.BINARY_GT,'<=':OpCode.BINARY_LE,'>=':OpCode.BINARY_GE,
                '&&':OpCode.BINARY_AND,'||':OpCode.BINARY_OR
            }
            self.compile_expr(e.left); self.compile_expr(e.right); self.emit(mp[e.op])
        elif isinstance(e, UnaryOp):
            self.compile_expr(e.operand); self.emit(OpCode.UNARY_NEG if e.op=='-' else OpCode.UNARY_NOT)
        elif isinstance(e, CallExpr):
            self.compile_expr(e.callee)
            for a in e.args: self.compile_expr(a)
            self.emit(OpCode.CALL, len(e.args))
        elif isinstance(e, IndexAccess):
            self.compile_expr(e.obj); self.compile_expr(e.index); self.emit(OpCode.INDEX_GET)
        elif isinstance(e, PropertyAccess):
            self.compile_expr(e.obj); self.emit(OpCode.PROPERTY_GET, e.prop)
        elif isinstance(e, ArrayLiteral):
            for x in e.elements: self.compile_expr(x)
            self.emit(OpCode.MAKE_ARRAY, len(e.elements))
        elif isinstance(e, MapLiteral):
            for k,v in e.pairs: self.compile_expr(k); self.compile_expr(v)
            self.emit(OpCode.MAKE_MAP, len(e.pairs))
        else: pass

    def compile_stmt(self, s):
        if isinstance(s, ExprStmt): self.compile_expr(s.expr)
        elif isinstance(s, VarDecl): self.compile_expr(s.value); self.emit(OpCode.DEFINE_VAR, s.name)
        elif isinstance(s, Assign): self.compile_expr(s.value); self.emit(OpCode.STORE_VAR, s.name)
        elif isinstance(s, IfStmt):
            self.compile_expr(s.condition)
            j = self.emit(OpCode.JUMP_IF_FALSE, None)
            for x in s.then_body: self.compile_stmt(x)
            e = self.emit(OpCode.JUMP, None)
            self.patch(j, len(self.instructions))
            for c,b in s.elif_branches:
                self.compile_expr(c)
                jj = self.emit(OpCode.JUMP_IF_FALSE, None)
                for x in b: self.compile_stmt(x)
                ee = self.emit(OpCode.JUMP, None)
                self.patch(jj, len(self.instructions))
                e = ee
            if s.else_body:
                for x in s.else_body: self.compile_stmt(x)
            self.patch(e, len(self.instructions))
        elif isinstance(s, WhileStmt):
            start = len(self.instructions)
            self.compile_expr(s.condition)
            exit = self.emit(OpCode.JUMP_IF_FALSE, None)
            for x in s.body: self.compile_stmt(x)
            self.emit(OpCode.JUMP, start)
            self.patch(exit, len(self.instructions))
        elif isinstance(s, ReturnStmt):
            if s.value: self.compile_expr(s.value)
            else: self.emit(OpCode.LOAD_NIL)
            self.emit(OpCode.RETURN)

    def compile(self, ast, source_file):
        self.constants = []; self.cmap = {}; self.instructions = []; self.functions = []
        structs,classes,enums,unions,imports = [],[],[],[],[]
        for s in ast:
            if isinstance(s, StructDecl): structs.append(s)
            elif isinstance(s, ClassDecl): classes.append(s)
            elif isinstance(s, EnumDecl): enums.append(s)
            elif isinstance(s, UnionDecl): unions.append(s)
            elif isinstance(s, ImportStmt): imports.append(s); self.emit(OpCode.IMPORT, (s.name,s.alias))
            elif isinstance(s, FuncDecl):
                save = self.instructions
                self.instructions = []
                for x in s.body: self.compile_stmt(x)
                if not any(isinstance(x,ReturnStmt) for x in s.body):
                    self.emit(OpCode.LOAD_NIL); self.emit(OpCode.RETURN)
                self.functions.append(BytecodeFunction(s.name,self.instructions,self.constants,len(s.params),True))
                self.instructions = save
            else: self.compile_stmt(s)
        if self.instructions:
            self.emit(OpCode.LOAD_NIL); self.emit(OpCode.RETURN)
            self.functions.insert(0, BytecodeFunction("__main__",self.instructions,self.constants,0,False))
        return CompiledModule(self.functions,self.constants,imports,structs,classes,enums,unions,source_file)

    def save(self, mod, path):
        with open(path,'wb') as f:
            f.write(b'VXOBJ'); f.write(struct.pack('>I',1))
            d = pickle.dumps(mod)
            f.write(struct.pack('>I',len(d))); f.write(d)

# ==================== 主程序 ====================
def main():
    import argparse
    p = argparse.ArgumentParser(description="VX Compiler + VPM System Calls")
    p.add_argument("input")
    p.add_argument("-o")
    args = p.parse_args()
    with open(args.input,'r',encoding='utf-8') as f: src = f.read()
    lex = Lexer(src)
    tok = lex.tokenize()
    parser = Parser(tok, src)
    ast = parser.parse()
    comp = Compiler()
    mod = comp.compile(ast, args.input)
    out = args.o or args.input.replace('.vx','.vxobj')
    comp.save(mod, out)
    print(f"Compiled: {out}")
    print("已内置 VPM 系统接口：sys_argv / os_system / file_read / file_write / file_exists")

if __name__ == "__main__":
    main()
