from primitive_object import PrimitiveObject
from boolean import Boolean
from null import Null
from rpython.rlib.debug import make_sure_not_resized


class ComplexObject(PrimitiveObject):
    __slots__ = ("fields", "size")
    _immutable_fields_ = ("fields", "size")

    def __init__(self, initial_size):
        self.size = initial_size
        self.fields = [Null()] * initial_size
        make_sure_not_resized(self.fields)

    def type_name(self):
        return "object"

    def get_value_at(self, index):
        assert index >= 0 and index < self.size
        return self.fields[index]

    def set_value_at(self, index, value):
        assert isinstance(value, PrimitiveObject)
        assert index >= 0 and index < self.size
        self.fields[index] = value

    def get_string(self):
        return "{" + ",".join([item.get_string() for item in self.fields]) + "}"

    # Structs are mutable references (assignment aliases them), so == compares
    # identity rather than contents.
    def eq(self, rhs):
        return Boolean(self is rhs)

    def neq(self, rhs):
        return Boolean(self is not rhs)
