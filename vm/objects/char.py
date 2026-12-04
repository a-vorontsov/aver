from primitive_object import PrimitiveObject
from boolean import wrap_bool, TRUE, FALSE
from null import Null


class Char(PrimitiveObject):
    __slots__ = ("value",)
    _immutable_fields_ = ("value",)

    def __init__(self, value):
        self.value = value

    def type_name(self):
        return "char"

    def get_string(self):
        return str(self.value)

    def _rhs(self, rhs, op):
        if not isinstance(rhs, Char):
            raise self.operand_error(op, rhs)
        return rhs.value

    def eq(self, rhs):
        if isinstance(rhs, Null):
            return FALSE
        return wrap_bool(self.value == self._rhs(rhs, "=="))

    def neq(self, rhs):
        if isinstance(rhs, Null):
            return TRUE
        return wrap_bool(self.value != self._rhs(rhs, "!="))
