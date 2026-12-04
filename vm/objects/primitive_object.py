from errors import AverRuntimeError


class PrimitiveObject(object):
    __slots__ = ("value",)
    _immutable_fields_ = ("value",)

    def type_name(self):
        return "value"

    def get_string(self):
        raise NotImplementedError()

    def pprint(self):
        print self.get_string()

    def unsupported(self, op):
        raise AverRuntimeError(
            "unsupported operation '%s' on %s" % (op, self.type_name()))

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

    def cmpand(self, rhs):
        self.unsupported("&&")

    def cmpor(self, rhs):
        self.unsupported("||")
