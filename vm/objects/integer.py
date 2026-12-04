from primitive_object import PrimitiveObject
from boolean import wrap_bool, TRUE, FALSE
from null import Null
from errors import AverRuntimeError


class Integer(PrimitiveObject):
    __slots__ = ("value",)
    _immutable_fields_ = ("value",)

    def __init__(self, value):
        self.value = value

    def type_name(self):
        return "int"

    def get_string(self):
        return str(self.value)

    def _rhs(self, rhs, op):
        if not isinstance(rhs, Integer):
            raise self.operand_error(op, rhs)
        return rhs.value

    def neg(self):
        return Integer(-self.value)

    def add(self, rhs):
        return Integer(self.value + self._rhs(rhs, "+"))

    def sub(self, rhs):
        return Integer(self.value - self._rhs(rhs, "-"))

    def mul(self, rhs):
        return Integer(self.value * self._rhs(rhs, "*"))

    def div(self, rhs):
        r = self._rhs(rhs, "/")
        if r == 0:
            raise AverRuntimeError("division by zero")
        return Integer(self.value // r)

    def mod(self, rhs):
        r = self._rhs(rhs, "%")
        if r == 0:
            raise AverRuntimeError("modulo by zero")
        return Integer(self.value % r)

    def eq(self, rhs):
        if isinstance(rhs, Null):
            return FALSE
        return wrap_bool(self.value == self._rhs(rhs, "=="))

    def neq(self, rhs):
        if isinstance(rhs, Null):
            return TRUE
        return wrap_bool(self.value != self._rhs(rhs, "!="))

    def lt(self, rhs):
        return wrap_bool(self.value < self._rhs(rhs, "<"))

    def le(self, rhs):
        return wrap_bool(self.value <= self._rhs(rhs, "<="))

    def gt(self, rhs):
        return wrap_bool(self.value > self._rhs(rhs, ">"))

    def ge(self, rhs):
        return wrap_bool(self.value >= self._rhs(rhs, ">="))
