import os

from opcodes import OpCode, bytecode_names
from frame import Frame
from function import Function

from objects.primitive_object import PrimitiveObject
from objects.boolean import Boolean, wrap_bool
from objects.char import Char
from objects.float import Float
from objects.integer import Integer
from objects.string import String
from objects.array import Array, ObjectArray, new_array
from objects.complex_object import ComplexObject, new_struct
from objects.null import Null, NULL
from errors import AverRuntimeError

from rpython.rlib import jit


def get_printable_location(pc, func, self):
    return "func %d, pc %d: %s %d %d" % (
        func.name, pc, bytecode_names[func.opcode_at(pc)],
        func.arg1_at(pc), func.arg2_at(pc))


# Print the frame state before every instruction. A module-level constant so
# RPython removes the tracing code entirely when it is off.
DEBUG_TRACE = False


jitdriver = jit.JitDriver(
    greens=["pc", "func", "self"],
    reds=["frame"],
    virtualizables=["frame"],
    get_printable_location=get_printable_location,
    is_recursive=True,
)


OUTPUT_BUFFER_SIZE = 8192


class VM(object):
    _immutable_fields_ = ["functions[*]"]

    def __init__(self, functions):
        self.functions = functions
        self.output = []
        self.output_size = 0
        self.input = ""
        self.input_eof = False

    def run(self, func, frame):
        """Run func in frame; return its result, or None for a void function."""
        pc = 0
        while True:
            jitdriver.jit_merge_point(pc=pc, func=func, self=self, frame=frame)

            opcode = func.opcode_at(pc)

            if DEBUG_TRACE:
                print "stack"
                frame.stack_print()
                print "locals"
                frame.local_print()
                print get_printable_location(pc, func, self)
                print "---"

            if opcode == OpCode.LOAD_CONST:
                frame.stack_push(func.literals[func.arg1_at(pc)])
            elif opcode == OpCode.LOAD_VAR:
                x = func.arg1_at(pc)
                value = frame.local_get(x)
                if value is None:
                    raise AverRuntimeError("variable read before it was set")
                frame.stack_push(value)
            elif opcode == OpCode.STORE_VAR:
                x = func.arg1_at(pc)
                new_value = frame.stack_pop()
                frame.local_set(x, new_value)

            elif opcode == OpCode.ADD:
                rhs = frame.stack_pop()
                lhs = frame.stack_pop()

                result = lhs.add(rhs)
                frame.stack_push(result)
            elif opcode == OpCode.SUBTRACT:
                rhs = frame.stack_pop()
                lhs = frame.stack_pop()

                result = lhs.sub(rhs)
                frame.stack_push(result)
            elif opcode == OpCode.DIVIDE:
                rhs = frame.stack_pop()
                lhs = frame.stack_pop()

                result = lhs.div(rhs)
                frame.stack_push(result)
            elif opcode == OpCode.MULTIPLY:
                rhs = frame.stack_pop()
                lhs = frame.stack_pop()

                result = lhs.mul(rhs)
                frame.stack_push(result)
            elif opcode == OpCode.MOD:
                rhs = frame.stack_pop()
                lhs = frame.stack_pop()

                result = lhs.mod(rhs)
                frame.stack_push(result)
            elif opcode == OpCode.CMPNEQ:
                rhs = frame.stack_pop()
                lhs = frame.stack_pop()

                result = lhs.neq(rhs)
                frame.stack_push(result)
            elif opcode == OpCode.CMPEQ:
                rhs = frame.stack_pop()
                lhs = frame.stack_pop()

                result = lhs.eq(rhs)
                frame.stack_push(result)
            elif opcode == OpCode.CMPGE:
                rhs = frame.stack_pop()
                lhs = frame.stack_pop()

                result = lhs.ge(rhs)
                frame.stack_push(result)
            elif opcode == OpCode.CMPGT:
                rhs = frame.stack_pop()
                lhs = frame.stack_pop()

                result = lhs.gt(rhs)
                frame.stack_push(result)
            elif opcode == OpCode.CMPLE:
                rhs = frame.stack_pop()
                lhs = frame.stack_pop()

                result = lhs.le(rhs)
                frame.stack_push(result)
            elif opcode == OpCode.CMPLT:
                rhs = frame.stack_pop()
                lhs = frame.stack_pop()

                result = lhs.lt(rhs)
                frame.stack_push(result)
            elif opcode == OpCode.NOT:
                value = self.expect_bool(frame.stack_pop(), "!")
                frame.stack_push(wrap_bool(not value))
            # && and ||: if the left operand decides the result, keep it and
            # jump over the right operand; otherwise pop it. Always forward.
            elif opcode == OpCode.JUMP_IF_FALSE_OR_POP:
                if not self.expect_bool(frame.stack_peek(), "&&"):
                    pc = pc + func.arg1_at(pc) + 1
                    continue
                frame.stack_pop()
            elif opcode == OpCode.JUMP_IF_TRUE_OR_POP:
                if self.expect_bool(frame.stack_peek(), "||"):
                    pc = pc + func.arg1_at(pc) + 1
                    continue
                frame.stack_pop()
            # Jump offsets are relative to the next instruction. A backward
            # jump closes a loop: tell the JIT at the loop header (the jump
            # target) and go straight back to jit_merge_point.
            elif opcode == OpCode.JUMP:
                target = pc + func.arg1_at(pc) + 1
                if target <= pc:
                    pc = target
                    jitdriver.can_enter_jit(
                        pc=pc, func=func, self=self, frame=frame)
                    continue
                pc = target
                continue
            elif opcode == OpCode.JUMP_TRUE:
                condition_result = frame.stack_pop()
                if not isinstance(condition_result, Boolean):
                    raise AverRuntimeError(
                        "condition is %s, not bool" % condition_result.type_name())

                if not condition_result.get_value():
                    target = pc + func.arg1_at(pc) + 1
                    if target <= pc:
                        pc = target
                        jitdriver.can_enter_jit(
                            pc=pc, func=func, self=self, frame=frame)
                        continue
                    pc = target
                    continue
            elif opcode == OpCode.PRINT:
                self.write(frame.stack_pop().get_string())
            elif opcode == OpCode.PRINTLN:
                self.write(frame.stack_pop().get_string() + "\n")
            elif opcode == OpCode.INPUT:
                frame.stack_push(Integer(self.read_int()))
            elif opcode == OpCode.MAKE_ARRAY:
                # The first element (on top) picks the storage kind; the
                # type checker guarantees the rest have the same type.
                n_elems = func.arg1_at(pc)
                if n_elems == 0:
                    value = new_array(0, NULL)
                else:
                    value = new_array(n_elems, frame.stack_peek())
                    for i in range(n_elems):
                        value.set_value_at(i, frame.stack_pop())
                frame.stack_push(value)
            elif opcode == OpCode.MAKE_EMPTY_ARRAY:
                n_elems = func.arg1_at(pc)
                fill = frame.stack_pop()
                if isinstance(fill, Array):
                    # Each row of T[m][n] gets its own copy, so rows don't
                    # alias each other.
                    value = ObjectArray(n_elems, fill)
                    for i in range(n_elems):
                        value.set_value_at(i, fill.copy())
                else:
                    value = new_array(n_elems, fill)
                frame.stack_push(value)
            elif opcode == OpCode.LOAD_FROM_ARRAY:
                idx = frame.stack_pop()
                assert isinstance(idx, Integer)
                var = self.expect_array(frame.stack_pop())
                tmp = var.get_value_at(idx.value)
                frame.stack_push(tmp)
            elif opcode == OpCode.STORE_TO_ARRAY:
                var = self.expect_array(frame.stack_pop())
                idx = frame.stack_pop()
                assert isinstance(idx, Integer)
                val = frame.stack_pop()
                var.set_value_at(idx.value, val)
                frame.stack_push(var)
            elif opcode == OpCode.MAKE_OBJECT:
                frame.stack_push(new_struct(func.arg1_at(pc)))
            elif opcode == OpCode.GET_FIELD:
                idx = func.arg1_at(pc)
                var = self.expect_object(frame.stack_pop())
                tmp = var.get_value_at(idx)
                frame.stack_push(tmp)
            elif opcode == OpCode.SET_FIELD:
                idx = func.arg1_at(pc)
                val = frame.stack_pop()
                assert isinstance(val, PrimitiveObject)
                var = self.expect_object(frame.stack_pop())
                var.set_value_at(idx, val)
                frame.stack_push(var)
            elif opcode == OpCode.CALL:
                new_func = self.functions[func.arg1_at(pc)]
                new_frame = Frame(new_func.num_locals, new_func.stack_size)
                for i in range(func.arg2_at(pc)):
                    new_frame.local_set(i, frame.stack_pop())
                result = self.run(new_func, new_frame)
                if result is not None:
                    frame.stack_push(result)
            elif opcode == OpCode.HALT:
                return None
            elif opcode == OpCode.RETURN:
                return frame.stack_pop()
            elif opcode == OpCode.PASS:
                pass
            elif opcode == OpCode.POP:
                frame.stack_pop()

            pc += 1

    def expect_bool(self, value, op):
        if not isinstance(value, Boolean):
            raise AverRuntimeError("operand of '%s' is %s, not bool"
                                   % (op, value.type_name()))
        return value.get_value()

    def expect_array(self, value):
        if isinstance(value, Array):
            return value
        if isinstance(value, Null):
            raise AverRuntimeError("indexing a null array")
        raise AverRuntimeError("indexing a %s value" % value.type_name())

    def expect_object(self, value):
        if isinstance(value, ComplexObject):
            return value
        if isinstance(value, Null):
            raise AverRuntimeError("accessing a field of null")
        raise AverRuntimeError("accessing a field of a %s value"
                               % value.type_name())

    # Program output is buffered and written in order with os.write; flush()
    # must run before the VM exits and before it reads input.
    def write(self, s):
        self.output.append(s)
        self.output_size += len(s)
        if self.output_size >= OUTPUT_BUFFER_SIZE:
            self.flush()

    def flush(self):
        data = "".join(self.output)
        self.output = []
        self.output_size = 0
        while len(data) > 0:
            written = os.write(1, data)
            data = data[written:]

    def readline(self):
        """Return the next line of stdin without its newline, or None at EOF."""
        self.flush()
        while True:
            newline = self.input.find("\n")
            if newline >= 0:
                line = self.input[:newline]
                self.input = self.input[newline + 1:]
                return line
            if self.input_eof:
                if len(self.input) == 0:
                    return None
                line = self.input
                self.input = ""
                return line
            data = os.read(0, 4096)
            if len(data) == 0:
                self.input_eof = True
            else:
                self.input += data

    def read_int(self):
        line = self.readline()
        if line is None:
            raise AverRuntimeError("input: unexpected end of input")
        start, end = 0, len(line)
        while start < end and line[start] in " \t\r":
            start += 1
        while end > start and line[end - 1] in " \t\r":
            end -= 1
        assert end >= 0
        line = line[start:end]
        try:
            return int(line)
        except ValueError:
            raise AverRuntimeError("input: '%s' is not an integer" % line)
