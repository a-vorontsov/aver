from errors import AverRuntimeError


class PrimitiveObject(object):
    __slots__ = ("value",)
    _immutable_fields_ = ("value",)

    def type_name(self):
        return "value"

    def get_string(self):
        raise NotImplementedError()

    def unsupported(self, op):
        raise AverRuntimeError(
            "unsupported operation '%s' on %s" % (op, self.type_name()))

    def operand_error(self, op, rhs):
        """The error for a binary operator whose operands have different
        types. Callers `raise` it themselves, so RPython knows the operand's
        type after the check."""
        return AverRuntimeError("invalid operands for '%s': %s and %s"
                                % (op, self.type_name(), rhs.type_name()))

    def neg(self):
        self.unsupported("-")

    def add(self, rhs):
        self.unsupported("+")

    def sub(self, rhs):
        self.unsupported("-")

    def mul(self, rhs):
        self.unsupported("*")

    def div(self, rhs):
        self.unsupported("/")

    def mod(self, rhs):
        self.unsupported("%")

    def eq(self, rhs):
        self.unsupported("==")

    def neq(self, rhs):
        self.unsupported("!=")

    def lt(self, rhs):
        self.unsupported("<")

    def le(self, rhs):
        self.unsupported("<=")

    def gt(self, rhs):
        self.unsupported(">")

    def ge(self, rhs):
        self.unsupported(">=")
