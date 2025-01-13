import struct
import time

class CustomVariable:
    def __init__(self, var_type, value, name, description):
        self.type = var_type  # Type of the value
        self.value = value  # The actual value
        self.size = self._get_size(value)  # Size of the value in bytes
        self.status = self._get_status_bytes()  # Default status as 2 bytes (uint16)
        self.timestamp1 = self._get_timestamp()  # First timestamp
        self.timestamp2 = self._get_timestamp()  # Second timestamp
        self.name = name  # Name of the variable
        self.description = description  # Description of the variable

    def _get_size(self, value):
        """Determine the size of the value based on its type."""
        if self.type=='int':
            return struct.calcsize('q') # 8bytes
        elif self.type=='float':
            return struct.calcsize('d') # double 8 bytes
        elif self.type=='uint8':
            return struct.calcsize('B') # uint8 1 bytes
        elif self.type=='uint16':
            return struct.calcsize('H') # uint16
        elif self.type=='uint64':
            return struct.calcsize('I')
        elif self.type=='sint64':
            return struct.calcsize('q')
        elif self.type=='sint16':
            return struct.calcsize('h')
        elif self.type=='double':
            return struct.calcsize('d')
        elif self.type=='string':
            return len(value.encode('utf-8'))
        elif self.type=='bytes':
            return len(value)


    def _get_status_bytes(self):
        """Return a default status as 2 bytes (uint16)."""
        return struct.pack('H', 0)  # Default status: 0

    def _get_timestamp(self):
        """Generate a timestamp with seconds and milliseconds."""
        sec = int(time.time())
        msec = int((time.time() * 1000) % 1000)
        return {
            'sec': struct.pack('I', sec),  # uint32 for seconds
            'msec': struct.pack('H', msec)  # uint16 for milliseconds
        }

    def parse_value(self):
        """Parse the value based on its type."""
        if self.type == 'int':
            return int(self.value)
        elif self.type == 'float' or self.type=='double':
            return float(self.value)
        elif self.type == 'uint8':
         return struct.unpack('B', self.value)[0]  # uint8
        elif self.type == 'uint16':
            return struct.unpack('H', self.value)[0]  # uint16
        elif self.type == 'uint32':
            return struct.unpack('I', self.value)[0]  
        elif self.type == 'uint64':
            return struct.unpack('Q', self.value)[0]  
        elif self.type == 'sint16':
            return struct.unpack('h', self.value)[0]  # sint16
        elif self.type == 'sint64':
            return struct.unpack('q', self.value)[0]
        elif self.type == 'string':
            return str(self.value)
        elif self.type == 'bytes':
            return bytes(self.value)
        else:
            raise ValueError(f"Unsupported type for parsing: {self.type}")

    def evaluate_expression(self, expression):
        """Evaluate an expression involving the variable."""
        try:
            return eval(expression)
        except Exception as e:
            if isinstance(self.value, bytes) and 'int' in str(e):
                raise ValueError("Cannot add an integer to bytes directly. Consider converting the types.")
        raise ValueError(f"Error evaluating expression: {e}")

    def __getattr__(self, item):
        """Handle attribute access for 'value' and 'status'."""
        if item == 'value':
            return self.parse_value()
        elif item == 'status':
            return self.status
        else:
            raise AttributeError(f"'{type(self).__name__}' object has no attribute '{item}'")

# Example Usage
a = CustomVariable(
    var_type='float',
    value= 12.5,
    name='Test Variable',
    description='An example variable with metadata.'
)

print("Value:", a.value)  # Access the parsed value
print("Size:", a.size)  # Size of the value
print("Status:", a.status)  # 2-byte status
print("Timestamp1:", a.timestamp1)  # First timestamp
print("Timestamp2:", a.timestamp2)  # Second timestamp
print("Expression Evaluation:", a.evaluate_expression("a.value"))

# Pack the value (float) into bytes
# packed_value = struct.pack('d', a.value)  # 'd' for double (float)
# print("Packed Value:", packed_value)  


# to convert byte-->int
# int.from_bytes(bytes, byteorder)
# bytes= input byte obj. .. here a.value
# byteorder= # it only takes big and little endian .. big endian is most sign byte-->66501 and little is least sign-->197121