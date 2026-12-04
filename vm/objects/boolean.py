from primitive_object import PrimitiveObject
from errors import AverRuntimeError
import null


class Boolean(PrimitiveObject):
    __slots__ = ("value",)
    _immutable_fields_ = ("value",)

    def __init__(self, value):
        self.value = value

    def type_name(self):
        return "bool"

    def get_value(self):
        return self.value

    def get_string(self):
        return "true" if self.value else "false"

    def _rhs(self, rhs, op):
        if not isinstance(rhs, Boolean):
            raise AverRuntimeError("invalid operands for '%s': bool and %s"
                                   % (op, rhs.type_name()))
        return rhs.value

    def eq(self, rhs):
        if isinstance(rhs, null.Null):
            return FALSE
        return wrap_bool(self.value == self._rhs(rhs, "=="))

    def neq(self, rhs):
        if isinstance(rhs, null.Null):
            return TRUE
        return wrap_bool(self.value != self._rhs(rhs, "!="))


# Shared instances: comparisons and bool arrays return these instead of
# allocating a new Boolean each time.
TRUE = Boolean(True)
FALSE = Boolean(False)


def wrap_bool(value):
    return TRUE if value else FALSE
