import ply.lex as lex
import ply.yacc as yacc
import math
import statistics
import struct
import time
from datetime import datetime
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


class CustomVariable:
    def __init__(self, var_type, value, name, description):
        self.type = var_type
        self.value = value
        self.size = self._get_size(value)
        self.status = self._get_status_bytes()
        self.timestamp1 = self._get_timestamp()
        self.timestamp2 = self._get_timestamp()
        self.name = name
        self.description = description

    def _get_size(self, value):
        if self.type == 'int':
            return struct.calcsize('q')  # 8bytes
        elif self.type == 'float':
            return struct.calcsize('d')  # double 8 bytes
        elif self.type == 'uint8':
            return struct.calcsize('B')  # uint8 1 byte
        elif self.type == 'uint16':
            return struct.calcsize('H')  # uint16 2 bytes
        elif self.type == 'uint64':
            return struct.calcsize('I')
        elif self.type == 'sint64':
            return struct.calcsize('q')
        elif self.type == 'sint16':
            return struct.calcsize('h')
        elif self.type == 'double':
            return struct.calcsize('d')
        elif self.type == 'string':
            return len(value.encode('utf-8'))
        elif self.type == 'bytes':
            return len(value)

    def _get_status_bytes(self):
        return 0  # Default status: 0

    def _get_timestamp(self):
        sec = int(time.time())
        msec = int((time.time() * 1000) % 1000)
        return {
            'sec': struct.pack('I', sec),
            'msec': struct.pack('H', msec)
        }
    def unpack_timestamp(self, timestamp):
        # Unpack the timestamp bytes into integers (seconds and milliseconds)
        sec = struct.unpack('I', timestamp['sec'])[0]
        msec = struct.unpack('H', timestamp['msec'])[0]
        return (sec, msec)

    def parse_value(self):
        if self.type == 'int':
            return int(self.value)
        elif self.type == 'float' or self.type == 'double':
            return float(self.value)
        elif self.type == 'uint8':
            return struct.unpack('B', self.value)[0]
        elif self.type == 'uint16':
            return struct.unpack('H', self.value)[0]
        elif self.type == 'uint32':
            return struct.unpack('I', self.value)[0]
        elif self.type == 'uint64':
            return struct.unpack('Q', self.value)[0]
        elif self.type == 'sint16':
            return struct.unpack('h', self.value)[0]
        elif self.type == 'sint64':
            return struct.unpack('q', self.value)[0]
        elif self.type == 'string':
            return str(self.value)
        elif self.type == 'bytes':
            return bytes(self.value)
        else:
            raise ValueError(f"Unsupported type for parsing: {self.type}")

    def evaluate_expression(self, expression):
        try:
            return eval(expression)
        except Exception as e:
            if isinstance(self.value, bytes) and 'int' in str(e):
                raise ValueError("Cannot add an integer to bytes directly. Consider converting the types.")
        raise ValueError(f"Error evaluating expression: {e}")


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
        'BITWISE_AND', 'BITWISE_OR', 'BITWISE_XOR','DOT'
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
    t_DOT=r'\.'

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
        if p[1] == 'ITE':
            p[0] = ParseTreeNode(type='ITE', value=p[1], valueType='mixed', children=[p[3], p[5], p[7]])
        else:
            p[0] = ParseTreeNode(type="FUNCTIONCALL", value=p[1], valueType="function", children=p[3])

        # Check if a dot notation follows the function result
        if isinstance(p[1], str) and '.' in p[1]:
            var_name, attr = p[1].split('.')
            p[0] = ParseTreeNode(type='DOT', value=f'{var_name}.{attr}', valueType='attribute', children=[p[3]])


    def p_expression_dot(self, p):
        '''expr : expr DOT VAR'''
        base = p[1]
    # Ensure base is substituted correctly to handle CustomVariable attributes
        base = self.substitute_val(base)
        # Now handle the base as a CustomVariable and attribute access
        if isinstance(base, CustomVariable):
            attr = p[3]  # Attribute after the dot
            if hasattr(base, attr):
                attr_value = getattr(base, attr)
                if attr == "timestamp1" or attr == "timestamp2":
                # Unpack the timestamp if it's one of the timestamp attributes
                    timestamp_data = getattr(base, attr)
                    sec, msec = base.unpack_timestamp(timestamp_data)
                    attr_value = (sec, msec)
            # Ensure you return the correct value type
                if isinstance(attr_value, (int, float)):
                    p[0] = ParseTreeNode(type="NUMBER", value=attr_value, valueType="float" if isinstance(attr_value, float) else "int")
                else:
                    raise ValueError(f"Unsupported attribute type for '{attr}' in CustomVariable.")
            else:
                raise AttributeError(f"CustomVariable does not have an attribute '{attr}'.")

        else:
            raise ValueError(f"Unsupported DOT base type: {base.type}")
        

    def p_expression_array(self, p):
        '''expr : VAR LBRACKET expr RBRACKET'''
        var_name = p[1]  # The array variable
        index_expr = p[3]  # The expression inside the brackets (index)
    
        p[0] = ParseTreeNode(type="Array", value=var_name, valueType="array", children=[index_expr])
    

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
        if node is None:
            raise ValueError("Cannot substitute values for a None node.")

    # Handle NUMBER types
        if node.type == "NUMBER":
            return node

    # Handle variable substitution
        elif node.type == "VAR":
            value = self.variable_dict.get(node.value)
            if isinstance(value, CustomVariable):
                if isinstance(value.value, list):
                    return ParseTreeNode(type="ARRAY", value=value.value, valueType="array")
                if hasattr (value, 'timestamp1'):
                    timestamp_value= self.unpack_timestamp(value.timestamp1)
                    return ParseTreeNode(type="TIMESTAMP", value= timestamp_value, valueType="timestamp")
                elif hasattr (value, 'timestamp2'):
                    timestamp_value= self.unpack_timestamp(value.timestamp2)
                    return ParseTreeNode(type="TIMESTAMP", value= timestamp_value, valueType="timestamp")
                return ParseTreeNode(type="NUMBER", value= value.value, valueType= value.type)
            elif value is None:
                raise ValueError(f"Variable '{node.value}' is not defined.")
        # If variable is not CustomVariable, assume it's a primitive type (int/float)
            return ParseTreeNode(type="NUMBER", value=value, valueType="float" if isinstance(value, float) else "int")
    
    
    # Handle DOT notation (e.g., a.value)
        elif node.type == "DOT":
            base = self.substitute_val(node.children[0])  # Get the base value

            if isinstance(base, CustomVariable):  # If base is a CustomVariable
                attr = node.value  # Get the attribute to access
                if hasattr(base, attr):
                    attr_value = getattr(base, attr)
                # Handle different types of attribute values
                    if isinstance(attr_value, dict):
                        return ParseTreeNode(type="DICT", value=attr_value, valueType="dict")
                    elif isinstance(attr_value, (int, float)):
                        return ParseTreeNode(type="NUMBER", value=attr_value, valueType="int" if isinstance(attr_value, int) else "float")
                    elif isinstance(attr_value, bytes):
                        
                    # Handle timestamp attributes
                        if attr == "timestamp1" or attr == "timestamp2":
                            timestamp_data = getattr(base, attr)
                            sec, msec = base.unpack_timestamp(timestamp_data)
                            attr_value = (sec, msec)
                        return ParseTreeNode(type="NUMBER", value=attr_value, valueType="int")
                    elif isinstance(attr_value, CustomVariable):
                        return attr_value
                    else:
                        raise ValueError(f"Unsupported attribute type for '{attr}' in CustomVariable.")
                else:
                    raise AttributeError(f"CustomVariable does not have an attribute '{attr}'.")

            raise ValueError(f"Unsupported DOT base type: {base.type}")

   
        elif node.type == "Array":
            array_var = self.substitute_val(ParseTreeNode(type="VAR", value=node.value))  # Resolve 'a'
    
            if not isinstance(array_var.value, list):
                raise TypeError(f"Expected a list for '{node.value}', but got {type(array_var.value)}")

            index = self.evaluate(node.children[0])  # Get the index
            if not isinstance(index, int):
                raise TypeError(f"Array index must be an integer, got {type(index)}")

            if 0 <= index < len(array_var.value):
                element_value = array_var.value[index]
                if isinstance(element_value, CustomVariable):
                    return element_value
                return CustomVariable(var_type="float" if isinstance(element_value, float) else "int",
                                  value=element_value, name=f"{node.value}[{index}]", description="Array Element")
            raise IndexError(f"Index {index} out of range for array '{node.value}'")

            
    # Handle binary operations (e.g., addition, subtraction, etc.)
        elif node.type == "BinOp":
            left = self.substitute_val(node.children[0])
            right = self.substitute_val(node.children[1])
            return ParseTreeNode(type="BinOp", value=node.value, children=[left, right], valueType=node.valueType)

    # Handle function calls (e.g., SIN, COS, etc.)
        elif node.type == "FUNCTIONCALL":
            func = getattr(math, node.value.lower(), None)
            if not func:
                raise ValueError(f"Function '{node.value}' is not supported.")
            arg = self.evaluate(self.substitute_val(node.children[0]))
            return ParseTreeNode(type="NUMBER", value=func(arg), valueType="float")

    # Return the node if no specific case is matched
        return node
    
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
        elif node.type=="FUNCTIONCALL_DOT":
            func_result = self.evaluate(node.children[0])
            if hasattr(func_result, node.value):
                return getattr(func_result, node.value)
        elif node.type == "Array":
            return self.substitute_val(node)
        else:
            raise AttributeError(f"Function result does not have attribute '{node.value}'.")
        return node.value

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
        args = [self.evaluate(arg) for arg in args]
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
        elif func == "EXPONENTIAL":
            return math.exp(args[0])
        raise ValueError(f"Unknown function '{func}'.")

    def parse(self, expression):
        return self.parser.parse(expression, lexer=self.lexer)