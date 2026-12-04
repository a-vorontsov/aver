import sys
import os

from opcodes import OpCode, stack_effect
from frame import Frame
from function import Function, INSTRUCTION_WIDTH

from objects.boolean import wrap_bool
from objects.char import Char
from objects.float import Float
from objects.integer import Integer
from objects.string import String
from objects.null import NULL

from vm import VM, jitdriver
from errors import AverRuntimeError

from rpython.rlib import rstackovf
from rpython.rlib import jit

BYTECODE_HEADER = "# Begin Aver Bytecode"
MAIN_FUNCTION = 0


class InvalidBytecodeFileException(Exception):
    def __init__(self, msg, file):
        self.msg = msg
        self.file = file

    def get_msg(self):
        return "Error: Invalid Aver Bytecode file\n%s\nFile:\t%s" % (self.msg, self.file)


def unescape(text):
    """Undo the compiler's escaping of string and char constants."""
    result = []
    i = 0
    while i < len(text):
        c = text[i]
        if c == "\\" and i + 1 < len(text):
            i += 1
            c = text[i]
            if c == "n":
                c = "\n"
            elif c == "t":
                c = "\t"
            elif c == "r":
                c = "\r"
            elif c == "0":
                c = "\0"
        result.append(c)
        i += 1
    return "".join(result)


def make_literal(opcode, text):
    if opcode == OpCode.LOAD_CONST_I:
        return Integer(int(text))
    elif opcode == OpCode.LOAD_CONST_F:
        return Float(float(text))
    elif opcode == OpCode.LOAD_CONST_B:
        return wrap_bool(text == "true")
    elif opcode == OpCode.LOAD_CONST_C:
        return Char(unescape(text)[0])
    else:
        assert opcode == OpCode.LOAD_CONST_S
        return String(unescape(text))


def make_function(name, params, body, returns_value):
    """Build a Function from its instruction lines (MAKE_FUNCTION excluded).

    Typed constants are moved into the function's literal table and replaced
    by LOAD_CONST; the local and operand stack sizes are computed here.
    """
    num_locals = params
    stack_size = 0
    max_stack_size = 0
    code = []
    literals = [NULL]
    # Constant index by opcode and text, so "1" the string and 1 the int
    # differ.
    literal_index = {}

    for ops in body:
        opcode = int(ops[0])

        if OpCode.LOAD_CONST_I <= opcode and opcode <= OpCode.LOAD_CONST_S:
            text = ops[1] if len(ops) > 1 else ""
            key = "%d:%s" % (opcode, text)
            index = literal_index.get(key, -1)
            if index < 0:
                literals.append(make_literal(opcode, text))
                index = len(literals) - 1
                literal_index[key] = index
            instruction = [OpCode.LOAD_CONST, index]
        else:
            instruction = [int(op) for op in ops]
        if len(instruction) > INSTRUCTION_WIDTH:
            raise ValueError
        code.extend(instruction)
        for i in range(INSTRUCTION_WIDTH - len(instruction)):
            code.append(0)

        if opcode == OpCode.STORE_VAR or opcode == OpCode.LOAD_VAR:
            num_locals = max(num_locals, instruction[1] + 1)

        if opcode == OpCode.CALL:
            stack_size += stack_effect(
                opcode, instruction[2], returns_value[instruction[1]])
        elif opcode == OpCode.MAKE_ARRAY:
            stack_size += stack_effect(opcode, instruction[1])
        else:
            stack_size += stack_effect(opcode)
        max_stack_size = max(max_stack_size, stack_size)

    # The JIT treats both lists as immutable, and RPython requires such lists
    # never to be resized, so copy them out of the lists built by appending.
    fixed_code = [0] * len(code)
    for i in range(len(code)):
        fixed_code[i] = code[i]
    fixed_literals = [literals[0]] * len(literals)
    for i in range(len(literals)):
        fixed_literals[i] = literals[i]
    return Function(name, fixed_code, num_locals, fixed_literals, max_stack_size)


def parse(program):
    parsed = []
    for line in program.split("\n"):
        if line != "":
            parsed.append(line.split("\t"))
    return parsed


def split_functions(program, filename):
    """Return {function id: (param count, body lines)} for a parsed program."""
    functions = {}
    i = 0
    while i < len(program):
        ops = program[i]
        i += 1
        if int(ops[0]) != OpCode.MAKE_FUNCTION:
            continue
        name = int(ops[1])
        params = int(ops[2])
        body = []
        while True:
            if i >= len(program):
                raise InvalidBytecodeFileException(
                    "function %d has no HALT" % name, filename)
            body.append(program[i])
            i += 1
            if int(body[-1][0]) == OpCode.HALT:
                break
        if name in functions:
            raise InvalidBytecodeFileException(
                "function %d defined twice" % name, filename)
        functions[name] = (params, body)
    return functions


def load(fp, filename):
    file_contents = ""
    read = os.read(fp, 4096)
    while len(read) > 0:
        file_contents += read
        read = os.read(fp, 4096)
    os.close(fp)
    program = parse(file_contents)

    if len(program) > 0 and program[0][0] == BYTECODE_HEADER:
        del program[0]
    else:
        raise InvalidBytecodeFileException("Cannot execute Aver Bytecode file. Please ensure that the file you're trying to run was generated by the compiler", filename)

    definitions = split_functions(program, filename)
    if MAIN_FUNCTION not in definitions:
        raise InvalidBytecodeFileException("no main function", filename)
    count = 0
    for name in definitions.keys():
        count = max(count, name + 1)

    # A function leaves a value on its caller's stack iff it can RETURN.
    returns_value = [False] * count
    for name, (params, body) in definitions.items():
        for ops in body:
            if int(ops[0]) == OpCode.RETURN:
                returns_value[name] = True

    functions = [None] * count
    for name, (params, body) in definitions.items():
        functions[name] = make_function(name, params, body, returns_value)
    return functions


def write_error(msg):
    os.write(2, msg + "\n")


# JIT settings that differ from RPython's defaults. Retracing lets a bridge
# jump into a copy of a loop specialised for its unboxed values, instead of
# boxing them first (e.g. ints read from int[] arrays); without it the
# interpreter benchmark is ~40% slower.
DEFAULT_JIT_PARAMS = "retrace_limit=3"

USAGE = """usage: %s [--jit PARAMS] <file.avb>

  --jit PARAMS  JIT settings as name=value pairs separated by commas (for
                example "threshold=500,retrace_limit=5"), "off" to disable
                the JIT, or "default" for RPython's defaults. The AVER_JIT
                environment variable is applied first; --jit wins.
                Aver's default is "%s"."""


def configure_jit(params):
    """Apply a --jit / AVER_JIT parameter string; False if it is invalid."""
    try:
        jit.set_user_param(jitdriver, params)
    except ValueError:
        write_error("Invalid JIT parameters: %s" % params)
        return False
    return True


def entry_point(argv):
    jit_params = None
    filename = None
    i = 1
    while i < len(argv):
        arg = argv[i]
        if arg == "--jit" and i + 1 < len(argv):
            jit_params = argv[i + 1]
            i += 2
        elif filename is None and not arg.startswith("-"):
            filename = arg
            i += 1
        else:
            filename = None
            break
    if filename is None:
        write_error(USAGE % (argv[0], DEFAULT_JIT_PARAMS))
        return 1

    configure_jit(DEFAULT_JIT_PARAMS)
    env_params = os.environ.get("AVER_JIT")
    if env_params is not None and not configure_jit(env_params):
        return 1
    if jit_params is not None and not configure_jit(jit_params):
        return 1

    try:
        fp = os.open(filename, os.O_RDONLY, 0777)
    except OSError:
        write_error("Unable to open file %s" % filename)
        return 1

    try:
        functions = load(fp, filename)
    except InvalidBytecodeFileException as e:
        write_error(e.get_msg())
        return 2
    except ValueError:
        write_error("Error: Invalid Aver Bytecode file\nmalformed number\nFile:\t%s"
                    % filename)
        return 2

    main_func = functions[MAIN_FUNCTION]
    vm = VM(functions)
    try:
        try:
            vm.run(main_func, Frame(main_func.num_locals, main_func.stack_size))
        finally:
            vm.flush()
    except AverRuntimeError as e:
        write_error("Runtime error: %s" % e.msg)
        return 3
    except rstackovf.StackOverflow:
        rstackovf.check_stack_overflow()
        write_error("Runtime error: stack overflow (recursion too deep)")
        return 3

    return 0


def target(driver, args):
    if driver.config.translation.jit:
        driver.exe_name = "aver"
    else:
        driver.exe_name = "aver-nojit"
    return entry_point


def jitpolicy(driver):
    from rpython.jit.codewriter.policy import JitPolicy
    return JitPolicy()


if __name__ == '__main__':
    # Running untranslated: the interpreter recurses once per Aver call, which
    # overflows the host's default recursion limit long before the translated
    # binary would. Much above 10000, PyPy runs out of C stack (segfault)
    # before raising RecursionError.
    sys.setrecursionlimit(10000)
    from rpython.translator.driver import TranslationDriver
    entry = target(TranslationDriver(), sys.argv)
    sys.exit(entry(sys.argv))
