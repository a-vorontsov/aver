from opcodes import bytecode_names

# Every instruction occupies INSTRUCTION_WIDTH slots of Function.code: the
# opcode followed by up to two operands (unused ones are 0). Jump offsets and
# pc values count instructions, not slots.
INSTRUCTION_WIDTH = 3


class Function(object):
    # Immutable so the JIT can constant-fold bytecode and constant reads:
    # with func a green variable, code[...] and literals[...] become
    # constants in traces instead of memory loads plus guards.
    _immutable_fields_ = ["name", "code[*]", "num_locals", "literals[*]",
                          "stack_size"]

    def __init__(self, name, code, num_locals, literals, stack_size):
        self.name = name
        self.code = code
        self.num_locals = num_locals
        self.literals = literals
        self.stack_size = stack_size

    def opcode_at(self, pc):
        return self.code[pc * INSTRUCTION_WIDTH]

    def arg1_at(self, pc):
        return self.code[pc * INSTRUCTION_WIDTH + 1]

    def arg2_at(self, pc):
        return self.code[pc * INSTRUCTION_WIDTH + 2]

    def print_func(self):
        print self.name
        for pc in range(len(self.code) // INSTRUCTION_WIDTH):
            print "%d: %s %d %d" % (pc, bytecode_names[self.opcode_at(pc)],
                                    self.arg1_at(pc), self.arg2_at(pc))
        print self.num_locals
        print "-------"
