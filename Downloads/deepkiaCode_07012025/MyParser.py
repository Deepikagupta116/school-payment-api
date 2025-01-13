import ply.lex as lex
import ply.yacc as yacc
import math
import statistics

# Define parse tree
class ParseTreeNode:
    def __init__(self, type, value=None, valueType=None, children=None):
        self.type = type
        self.value = value
        self.valueType = valueType
        self.children = children or []

    def __repr__(self):
        if not self.children:
            return f"{self.type}({self.value})"
        return f"{self.type}({self.value}, {self.valueType}, {', '.join(map(str, self.children))})"

class MyParser:
    reserved = {
        'ITE': 'ITE',
        'MIN': 'MIN',
        'MAX': 'MAX',
        'MEAN': 'MEAN',
        'SQRT': 'SQRT',
        'SIN': 'SIN',
        'COS': 'COS',
        'TAN': 'TAN',
        'ASIN': 'ASIN',
        'MEDIAN': 'MEDIAN',
        'LOG': 'LOG',
        'EXPONENTIAL': 'EXPONENTIAL',
        'LN': 'LN',
    }

    tokens = [
        'NUMBER', 'COMMA', 'PLUS', 'MINUS', 'MULT', 'DIV', 'GT', 'LT',
        'LPAREN', 'RPAREN', 'VAR', 'RBRACKET', 'LBRACKET', 'EQUALS',
        'BITWISE_AND', 'BITWISE_OR', 'BITWISE_XOR'
    ] + list(reserved.values())

    t_PLUS = r'\+'
    t_MINUS = r'-'
    t_MULT = r'\*'
    t_DIV = r'/'
    t_LPAREN = r'\('
    t_RPAREN = r'\)'
    t_COMMA = r','
    t_GT = r'>'
    t_LT = r'<'
    t_LBRACKET = r'\['
    t_RBRACKET = r'\]'
    t_EQUALS = r'='
    t_BITWISE_AND = r'\&'
    t_BITWISE_OR = r'\|'
    t_BITWISE_XOR = r'\^'

    precedence = (
        ('left', 'PLUS', 'MINUS'),
        ('left', 'MULT', 'DIV'),
        ('left', 'BITWISE_AND', 'BITWISE_OR', 'BITWISE_XOR', 'ASIN','SIN','COS','TAN','EXPONENTIAL','LOG', 'LN'),
        ('left', 'GT', 'LT'),
    )

    def t_NUMBER(self, t):
        r'\d+(\.\d*)?'
        t.value = float(t.value) if '.' in t.value else int(t.value)
        return t

    def t_VAR(self, t):
        r'[a-zA-Z_][a-zA-Z0-9_]*'
        t.type = self.reserved.get(t.value, 'VAR')
        return t

    t_ignore = ' \t'

    def __init__(self, variable_dict=None):
        self.variable_dict = variable_dict or {}
        self.lexer = None
        self.parser = None
        self.build()

    def build(self):
        self.lexer = lex.lex(module=self)
        self.parser = yacc.yacc(module=self, debug=False)

    def t_error(self, t):
        raise ValueError(f"Illegal character '{t.value[0]}'")
        t.lexer.skip(1)

    # Parsing rules
    def p_expression_number(self, p):
        '''expr : NUMBER'''
        p[0] = ParseTreeNode(type="NUMBER", value=p[1], valueType="float" if isinstance(p[1], float) else "int")

    def p_expression_binop(self, p):
        '''expr : expr PLUS expr
                | expr MINUS expr
                | expr MULT expr
                | expr DIV expr
                | expr LT expr
                | expr GT expr
                | expr BITWISE_AND expr
                | expr BITWISE_OR expr
                | expr BITWISE_XOR expr'''
        result_type = 'float' if 'float' in [p[1].valueType, p[3].valueType] else 'int'
        p[0] = ParseTreeNode(type="BinOp", value=p[2], children=[p[1], p[3]], valueType=result_type)

    def p_expression_function(self, p):
        '''expr : VAR LPAREN expr_list RPAREN
                | SIN LPAREN expr_list RPAREN
                | ASIN LPAREN expr_list RPAREN
                | TAN LPAREN expr_list RPAREN
                | COS LPAREN expr_list RPAREN
                | EXPONENTIAL LPAREN expr_list RPAREN
                | LOG LPAREN expr_list RPAREN
                | LN LPAREN expr_list RPAREN
                | MAX LPAREN expr_list RPAREN
                | MIN LPAREN expr_list RPAREN
                | MEDIAN LPAREN expr_list RPAREN
                | SQRT LPAREN expr_list RPAREN
                | MEAN LPAREN expr_list RPAREN
                | ITE LPAREN expr COMMA expr COMMA expr RPAREN'''
        if p[1]=='ITE':
            p[0]= ParseTreeNode(type='ITE', value= p[1], valueType='mixed',children=[p[3],p[5],p[7]])
        else:
            p[0] = ParseTreeNode(type="FUNCTIONCALL", value=p[1], valueType="function", children=p[3])

    def p_expression_array(self, p):
        '''expr : VAR LBRACKET expr RBRACKET'''
        p[0] = ParseTreeNode(type="Array", value=p[1], valueType="array", children=[p[3]])

    def p_expression_var(self, p):
        '''expr : VAR'''
        p[0] = ParseTreeNode(type="VAR", value=p[1], valueType="variable")

    def p_expr_list(self, p):
        '''expr_list : expr
                     | expr COMMA expr_list'''
        if len(p) == 2:
            p[0] = [p[1]]
        else:
            p[0] = [p[1]] + p[3]

    def p_error(self, p):
        raise SyntaxError(f"Syntax error at '{p.value}'") if p else SyntaxError("Syntax error at EOF")

    def substitute_val(self, node):
        if node.type == "NUMBER":
            return node
        elif node.type == "VAR":
            value = self.variable_dict.get(node.value)
            if value is None:
                raise ValueError(f"Variable '{node.value}' is not defined.")
            if isinstance(value, list):
                return ParseTreeNode(
                    type="LIST", value=value, valueType="list",
                    children=[ParseTreeNode(type="NUMBER", value=v, valueType="float" if isinstance(v, float) else "int") for v in value]
                )
            elif isinstance(value, (int, float)):
                return ParseTreeNode(type="NUMBER", value=value, valueType="float" if isinstance(value, float) else "int")
            else:
                raise ValueError(f"Variable '{node.value}' must be a number or list.")
        elif node.type == "BinOp":
            left = self.substitute_val(node.children[0])
            right = self.substitute_val(node.children[1])
            if left.type == "LIST" or right.type == "LIST":
                return self.handle_list_binop(node, left, right)
            return ParseTreeNode(type="BinOp", value=node.value, children=[left, right], valueType=node.valueType)
        elif node.type == "FUNCTIONCALL":
            return ParseTreeNode(
                type="FUNCTIONCALL", value=node.value, valueType=node.valueType,
                children=[self.substitute_val(child) for child in node.children]
            )
        elif node.type == "Array":
            array_name = node.value
            index = self.evaluate(self.substitute_val(node.children[0]))
            array = self.variable_dict.get(array_name)
            if not isinstance(array, list) or not (0 <= index < len(array)):
                raise IndexError(f"Array '{array_name}' index '{index}' out of range.")
            return ParseTreeNode(type="NUMBER", value=array[index], valueType="int" if isinstance(array[index], int) else "float")
        return node

    def handle_list_binop(self, node, left, right):
        if left.type == "LIST" and right.type == "LIST":
            if len(left.children) != len(right.children):
                raise ValueError("Lists must have the same length for binary operations.")
            # return ParseTreeNode(
            #     type="LIST", value=None, valueType="list",
            #     children=[ParseTreeNode(type="BinOp", value=node.value, children=[l, r]) for l, r in zip(left.children, right.children)]
            # )
            # Sum the elements of both lists
            left_sum = sum(self.evaluate(child) for child in left.children)
            right_sum = sum(self.evaluate(child) for child in right.children)
        
        # Now perform the binary operation between the summed values
            return ParseTreeNode(
                type="NUMBER",  # The result is a single number
                value=self.perform_operation(node.value, left_sum, right_sum),  # Apply the binary operation
                valueType="float" if isinstance(left_sum, float) or isinstance(right_sum, float) else "int"
            )
        elif left.type=='LIST':
            return ParseTreeNode(type='LIST', value= None,valueType='list', children=[ParseTreeNode(type='BinOp', value= node.value, children=[child, right]) for child in left.children])
        elif right.type=='LIST':
            return ParseTreeNode(type='LIST',value= node.value, valueType='list', children=[ParseTreeNode(type='BinOp', value= node.value, children=[left,child]) for child in right.children])
        raise ValueError("Invalid operation between list and scalar.")

    def evaluate(self, node):
        if node.type == "NUMBER":
            return node.value
        elif node.type == "BinOp":
            left = self.evaluate(node.children[0])
            right = self.evaluate(node.children[1])
            return self.perform_operation(node.value, left, right)
        elif node.type == "FUNCTIONCALL":
            args = [self.evaluate(child) for child in node.children]
            return self.perform_function(node.value, args)
        elif node.type == "LIST":
            return [self.evaluate(child) for child in node.children]
        elif node.type == "Array":
            return self.evaluate(self.substitute_val(node))
        elif node.type == "ITE":
        # Evaluate the condition
            condition = self.evaluate(node.children[0])
            if not isinstance(condition, (int, float, bool)):
                raise ValueError(f"Condition in ITE must evaluate to a boolean or numeric type, got {type(condition)}")
        
        # Interpret numeric values as boolean (0 = False, non-zero = True)
            condition = bool(condition)
        
        # Evaluate and return the "then" or "else" branch
            if condition:
                return self.evaluate(node.children[1])
            else:
                return self.evaluate(node.children[2])
        raise ValueError(f"Cannot evaluate node of type '{node.type}'.")



    def perform_operation(self, op, left, right):
        if op == '+':
            return left + right
        elif op == '-':
            return left - right
        elif op == '*':
            return left * right
        elif op == '/':
            return left / right
        elif op == '>':
            return left > right
        elif op == '<':
            return left < right
        elif op == '&':
            return int(left) & int(right)
        elif op == '|':
            return int(left) | int(right)
        elif op == '^':
            return int(left) ^ int(right)
        raise ValueError(f"Unknown operator '{op}'.")

    def perform_function(self, func, args):
        def flatten(lst):
            result = []
            for item in lst:
                if isinstance(item, list):
                    result.extend(flatten(item))
                else:
                    result.append(item)
            return result

        args = flatten(args)
        if func == "SIN":
            return math.sin(args[0])
        elif func == "COS":
            return math.cos(args[0])
        elif func == "TAN":
            return math.tan(args[0])
        elif func == "SQRT":
            return math.sqrt(args[0])
        elif func == "MIN":
            return min(args)
        elif func == "MAX":
            return max(args)
        elif func == "MEAN":
            return statistics.mean(args)
        elif func == "MEDIAN":
            return statistics.median(args)
        elif func == "LOG":
            return math.log10(args[0])
        elif func == "LN":
            return math.log(args[0])
        elif func=='ASIN':
            return math.asin(args[0])
        elif func == "EXPONENTIAL":
            return math.exp(args[0])
        raise ValueError(f"Unknown function '{func}'.")

    def parse(self, expression):
        return self.parser.parse(expression, lexer=self.lexer)
