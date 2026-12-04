from rpython.rlib.debug import make_sure_not_resized
from rpython.rlib import jit


class Frame(object):
    """Locals and operand stack of one function activation.

    A frame holds no pointer to its caller: a returning function hands its
    result back as the return value of VM.run. Storing the caller's frame
    here made the (virtualizable) frame escape, which aborted every trace
    through a recursive call.
    """
    _immutable_fields_ = ["stack", "locals"]
    _virtualizable_ = ["stack[*]", "stacktop", "locals[*]"]

    def __init__(self, num_locals, stack_size):
        self = jit.hint(self, access_directly=True, fresh_virtualizable=True)
        self.locals = [None] * (num_locals + 1)
        make_sure_not_resized(self.locals)
        self.stack = [None] * (stack_size + 1)
        make_sure_not_resized(self.stack)
        self.stacktop = 0

    def stack_push(self, item):
        position = self.stacktop
        assert position >= 0
        self.stack[position] = item
        self.stacktop = position + 1

    def stack_pop(self):
        position = self.stacktop - 1
        assert position >= 0
        item = self.stack[position]
        self.stack[position] = None
        self.stacktop = position
        return item

    def stack_peek(self):
        position = self.stacktop - 1
        assert position >= 0
        return self.stack[position]

    def local_set(self, index, value):
        assert index >= 0 and index < len(self.locals)
        self.locals[index] = value

    def local_get(self, index):
        assert index >= 0 and index < len(self.locals)
        return self.locals[index]

    def stack_print(self):
        result = ""
        for item in self.stack:
            if item is not None:
                result += "| %s |" % (item.get_string())
            else:
                result += "| None |"
        print result

    def local_print(self):
        result = ""
        for item in self.locals:
            if item is not None:
                result += "{ %s }" % (item.get_string())
            else:
                result += "{ None }"
        print result
