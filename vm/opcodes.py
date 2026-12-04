
class OpCode(object):
    LOAD_CONST = 0
    LOAD_CONST_I = 1
    LOAD_CONST_F = 2
    LOAD_CONST_B = 3
    LOAD_CONST_C = 4
    LOAD_CONST_S = 5
    LOAD_VAR = 6
    ADD = 7
    MULTIPLY = 8
    DIVIDE = 9
    SUBTRACT = 10
    MOD = 11
    STORE_VAR = 12
    PRINT = 13
    PRINTLN = 14
    INPUT = 15
    CMPNEQ = 16
    CMPEQ = 17
    CMPLT = 18
    CMPLE = 19
    CMPGT = 20
    CMPGE = 21
    # 22, 23: retired (eager && and ||)
    JUMP = 24
    JUMP_TRUE = 25
    MAKE_ARRAY = 26
    MAKE_EMPTY_ARRAY = 27
    LOAD_FROM_ARRAY = 28
    STORE_TO_ARRAY = 29
    MAKE_OBJECT = 30
    GET_FIELD = 31
    SET_FIELD = 32
    CALL = 33
    MAKE_FUNCTION = 34
    HALT = 35
    RETURN = 36
    # 37: retired (pass compiles to nothing)
    POP = 38
    NOT = 39
    JUMP_IF_FALSE_OR_POP = 40
    JUMP_IF_TRUE_OR_POP = 41
    NEG = 42


# Net change in operand stack depth for each opcode. MAKE_ARRAY and CALL also
# pop their operand count; see stack_effect().
_stack_effects = [
    1,   # LOAD_CONST
    1,   # LOAD_CONST_I
    1,   # LOAD_CONST_F
    1,   # LOAD_CONST_B
    1,   # LOAD_CONST_C
    1,   # LOAD_CONST_S
    1,   # LOAD_VAR
    -1,  # ADD
    -1,  # MULTIPLY
    -1,  # DIVIDE
    -1,  # SUBTRACT
    -1,  # MOD
    -1,  # STORE_VAR
    -1,  # PRINT
    -1,  # PRINTLN
    1,   # INPUT
    -1,  # CMPNEQ
    -1,  # CMPEQ
    -1,  # CMPLT
    -1,  # CMPLE
    -1,  # CMPGT
    -1,  # CMPGE
    0,   # 22: retired
    0,   # 23: retired
    0,   # JUMP
    -1,  # JUMP_TRUE
    1,   # MAKE_ARRAY: pops its n elements, pushes the array
    0,   # MAKE_EMPTY_ARRAY: pops the fill value, pushes the array
    -1,  # LOAD_FROM_ARRAY: pops array and index, pushes the element
    -2,  # STORE_TO_ARRAY: pops array, index and value, pushes the array
    1,   # MAKE_OBJECT
    0,   # GET_FIELD
    -1,  # SET_FIELD: pops object and value, pushes the object
    0,   # CALL: pops its n arguments, pushes the result if there is one
    0,   # MAKE_FUNCTION
    0,   # HALT
    -1,  # RETURN
    0,   # 37: retired
    -1,  # POP
    0,   # NOT
    -1,  # JUMP_IF_FALSE_OR_POP: pops when it falls through; when it jumps
    -1,  # JUMP_IF_TRUE_OR_POP:  the kept value stands in for the skipped
         #                       right operand, which would push one
    0,   # NEG
]


def stack_effect(opcode, operand_count=0, returns_value=False):
    """Net stack effect of one instruction.

    operand_count is the element count of MAKE_ARRAY or the argument count of
    CALL; returns_value says whether a CALL's callee pushes a result.
    """
    assert opcode >= 0 and opcode < len(_stack_effects)
    effect = _stack_effects[opcode] - operand_count
    if returns_value:
        effect += 1
    return effect


def _bytecode_names(cls):
    names = [attr for attr in dir(cls) if not callable(
        attr) and not attr.startswith("__")]
    values = {}
    for name in names:
        values[getattr(cls, name)] = name

    return values


bytecode_names = _bytecode_names(OpCode)
