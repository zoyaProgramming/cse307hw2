class Type: pass

class IntType(Type): pass

class FloatType(Type): pass

class ArrayType(Type):
  def __init__(self, base_type, size):
    self.base_type = base_type
    self.size = size

class RecordType(Type):
  def __init__(self, fields):
  # fields is a dictionary mapping string names to Type objects
    self.fields = fields


# Write a Python function is_structurally_equivalent(t1: Type, t2: Type) -> bool.
# Two types are structurally equivalent if they are the same primitive type, arrays of the same size and
# equivalent base types, 
# or records with the exact same field names and structurally equivalent types for those
# fields. The order of fields in the dictionary does not matter
def is_structually_equivalent(t1: Type, t2: Type) -> bool:
  if  isinstance(t1, RecordType) and isinstance(t2, RecordType):
    return t1.fields == t2.fields 
  elif isinstance(t1, ArrayType) and isinstance(t2, ArrayType):
    return t1.size == t2.size and t1.base_type == t2.base_type
  return False


# can_coerce(t_from: Type, t_to: Type) -> bool
# This function must obey the the following rules:
# 1. Reflexivity: Any type can coerce to itself.
# 2. Primitives: IntType can coerce to FloatType (but not vice versa).
# 3. Arrays: An ArrayType Acan coerce to an ArrayType Bif they have the same size and the base type
# of Acan coerce to the base type of B.
# 4. Records (Width and Depth Subtyping): A RecordType Acan coerce to a RecordType B if A
# contains at least all the field names present in B, 
# and for every field in B, the corresponding field in A
# can coerce to it.
# 3

def can_coerce(t_from: Type, t_to: Type) -> bool:
  if is_structually_equivalent(t_from, t_to ): return True
  elif isinstance(t_from, IntType) and isinstance(t_to, FloatType): return True
  elif isinstance(t_from, ArrayType) and isinstance(t_to, ArrayType):
    #
    if(t_from.size == t_to.size and can_coerce(t_to.base_type, t_from)) return True
  elif isinstance(t_from, RecordType) and isinstance(t_to, RecordType):
    #check if A contains all field names
    return all(field in t_to and can_coerce(value, t_from[field]) for (field, value) in t_from)
  return False

       
    
    
