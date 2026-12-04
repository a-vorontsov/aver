from primitive_object import PrimitiveObject
from boolean import wrap_bool
from null import Null
from errors import AverRuntimeError


class Char(PrimitiveObject):
    __slots__ = ("value",)
    _immutable_fields_ = ("value",)

    def __init__(self, value):
        self.value = value

    def type_name(self):
        return "char"

    def get_value(self):
        return self.value

    def get_string(self):
        return str(self.value)

    def _rhs(self, rhs, op):
        if not isinstance(rhs, Char):
            raise AverRuntimeError("invalid operands for '%s': char and %s"
                                   % (op, rhs.type_name()))
        return rhs.value

    def eq(self, rhs):
        if isinstance(rhs, Null):
            return wrap_bool(False)
        return wrap_bool(self.value == self._rhs(rhs, "=="))

    def neq(self, rhs):
        if isinstance(rhs, Null):
            return wrap_bool(True)
        return wrap_bool(self.value != self._rhs(rhs, "!="))
