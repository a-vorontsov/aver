from primitive_object import PrimitiveObject
from boolean import wrap_bool
from null import Null
from errors import AverRuntimeError


class Integer(PrimitiveObject):
    __slots__ = ("value",)
    _immutable_fields_ = ("value",)

    def __init__(self, value):
        self.value = value

    def type_name(self):
        return "int"

    def get_value(self):
        return self.value

    def get_string(self):
        return str(self.value)

    def _rhs(self, rhs, op):
        if not isinstance(rhs, Integer):
            raise AverRuntimeError("invalid operands for '%s': int and %s"
                                   % (op, rhs.type_name()))
        return rhs.value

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
            return wrap_bool(False)
        return wrap_bool(self.value == self._rhs(rhs, "=="))

    def neq(self, rhs):
        if isinstance(rhs, Null):
            return wrap_bool(True)
        return wrap_bool(self.value != self._rhs(rhs, "!="))

    def lt(self, rhs):
        return wrap_bool(self.value < self._rhs(rhs, "<"))

    def le(self, rhs):
        return wrap_bool(self.value <= self._rhs(rhs, "<="))

    def gt(self, rhs):
        return wrap_bool(self.value > self._rhs(rhs, ">"))

    def ge(self, rhs):
        return wrap_bool(self.value >= self._rhs(rhs, ">="))
