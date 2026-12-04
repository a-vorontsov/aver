from primitive_object import PrimitiveObject
from boolean import Boolean
from null import Null
from errors import AverRuntimeError
from rpython.rlib.debug import make_sure_not_resized


class Array(PrimitiveObject):
    __slots__ = ("list", "size")
    _immutable_fields_ = ("list", "size")

    def __init__(self, initial_size):
        self.size = initial_size
        self.list = [None] * initial_size
        make_sure_not_resized(self.list)

    def type_name(self):
        return "array"

    def check_index(self, index):
        if index < 0 or index >= self.size:
            raise AverRuntimeError("array index %d out of bounds (length %d)"
                                   % (index, self.size))

    def get_value_at(self, index):
        self.check_index(index)
        return self.list[index]

    def set_value_at(self, index, value):
        assert isinstance(value, PrimitiveObject)
        self.check_index(index)
        self.list[index] = value

    def copy(self):
        """Copy this array and, recursively, any arrays nested in it."""
        result = Array(self.size)
        for i in range(self.size):
            item = self.list[i]
            if isinstance(item, Array):
                item = item.copy()
            result.list[i] = item
        return result

    def set_list(self, new_list):
        assert len(new_list) == self.size
        self.list = new_list

    def get_string(self):
        return "[" + ",".join([item.get_string() for item in self.list]) + "]"

    def add(self, rhs):
        if not isinstance(rhs, Array):
            raise AverRuntimeError("invalid operands for '+': array and %s"
                                   % rhs.type_name())
        tmp = Array(self.size + rhs.size)
        tmp.set_list(self.list + rhs.list)
        return tmp

    # Arrays are mutable references: == compares identity, like structs.
    def eq(self, rhs):
        return Boolean(self is rhs)

    def neq(self, rhs):
        return Boolean(self is not rhs)
