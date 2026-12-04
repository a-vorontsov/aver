from rpython.rlib.rfloat import formatd, DTSF_ADD_DOT_0

from primitive_object import PrimitiveObject
from boolean import wrap_bool
from null import Null
from errors import AverRuntimeError


class Float(PrimitiveObject):
    __slots__ = ("value",)
    _immutable_fields_ = ("value",)

    def __init__(self, value):
        self.value = value

    def type_name(self):
        return "float"

    def get_value(self):
        return self.value

    def get_string(self):
        # Shortest repr that round-trips (as Python's repr). str() would
        # differ between the untranslated VM and the translated binary.
        return formatd(self.value, "r", 0, DTSF_ADD_DOT_0)

    def _rhs(self, rhs, op):
        if not isinstance(rhs, Float):
            raise AverRuntimeError("invalid operands for '%s': float and %s"
                                   % (op, rhs.type_name()))
        return rhs.value

    def add(self, rhs):
        return Float(self.value + self._rhs(rhs, "+"))

    def sub(self, rhs):
        return Float(self.value - self._rhs(rhs, "-"))

    def mul(self, rhs):
        return Float(self.value * self._rhs(rhs, "*"))

    def div(self, rhs):
        r = self._rhs(rhs, "/")
        if r == 0.0:
            raise AverRuntimeError("division by zero")
        return Float(self.value / r)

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
