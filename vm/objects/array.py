from rpython.rlib.debug import make_sure_not_resized

from primitive_object import PrimitiveObject
from boolean import Boolean, wrap_bool
from integer import Integer
from float import Float
from null import NULL
from errors import AverRuntimeError


class Array(PrimitiveObject):
    """A fixed-size array. int, float and bool arrays store raw values
    (IntArray, FloatArray, BoolArray); everything else stores objects
    (ObjectArray). The type checker guarantees an array only ever receives
    values of its element type, so the kind is chosen once, at creation,
    from the elements or fill value (see new_array)."""
    _immutable_fields_ = ["size"]

    def type_name(self):
        return "array"

    def check_index(self, index):
        if index < 0 or index >= self.size:
            raise AverRuntimeError("array index %d out of bounds (length %d)"
                                   % (index, self.size))

    def get_value_at(self, index):
        self.check_index(index)
        return self.get(index)

    def set_value_at(self, index, value):
        self.check_index(index)
        self.set(index, value)

    # Unchecked element access; index is known to be in range.
    def get(self, index):
        raise NotImplementedError

    def set(self, index, value):
        raise NotImplementedError

    def copy(self):
        """Copy this array and, recursively, any arrays nested in it."""
        raise NotImplementedError

    def wrong_type(self, kind, value):
        raise AverRuntimeError("cannot store %s in %s array" % (value.type_name(), kind))

    def get_string(self):
        return "[" + ",".join([self.get(i).get_string() for i in range(self.size)]) + "]"

    # Arrays are mutable references: == compares identity, like structs.
    def eq(self, rhs):
        return wrap_bool(self is rhs)

    def neq(self, rhs):
        return wrap_bool(self is not rhs)


class IntArray(Array):
    _immutable_fields_ = ["items"]

    def __init__(self, size, fill):
        self.size = size
        self.items = [fill] * size
        make_sure_not_resized(self.items)

    def get(self, index):
        return Integer(self.items[index])

    def set(self, index, value):
        if not isinstance(value, Integer):
            self.wrong_type("an int", value)
        self.items[index] = value.value

    def copy(self):
        result = IntArray(self.size, 0)
        for i in range(self.size):
            result.items[i] = self.items[i]
        return result


class FloatArray(Array):
    _immutable_fields_ = ["items"]

    def __init__(self, size, fill):
        self.size = size
        self.items = [fill] * size
        make_sure_not_resized(self.items)

    def get(self, index):
        return Float(self.items[index])

    def set(self, index, value):
        if not isinstance(value, Float):
            self.wrong_type("a float", value)
        self.items[index] = value.value

    def copy(self):
        result = FloatArray(self.size, 0.0)
        for i in range(self.size):
            result.items[i] = self.items[i]
        return result


class BoolArray(Array):
    _immutable_fields_ = ["items"]

    def __init__(self, size, fill):
        self.size = size
        self.items = [fill] * size
        make_sure_not_resized(self.items)

    def get(self, index):
        return wrap_bool(self.items[index])

    def set(self, index, value):
        if not isinstance(value, Boolean):
            self.wrong_type("a bool", value)
        self.items[index] = value.value

    def copy(self):
        result = BoolArray(self.size, False)
        for i in range(self.size):
            result.items[i] = self.items[i]
        return result


class ObjectArray(Array):
    """Strings, chars, structs, nested arrays, nulls and generic elements."""
    _immutable_fields_ = ["items"]

    def __init__(self, size, fill):
        self.size = size
        self.items = [fill] * size
        make_sure_not_resized(self.items)

    def get(self, index):
        return self.items[index]

    def set(self, index, value):
        assert isinstance(value, PrimitiveObject)
        self.items[index] = value

    def copy(self):
        result = ObjectArray(self.size, NULL)
        for i in range(self.size):
            item = self.items[i]
            if isinstance(item, Array):
                item = item.copy()
            result.items[i] = item
        return result


def new_array(size, fill):
    """An array of `size` elements, all `fill`, with storage chosen by the
    fill value's type. Nested arrays are not copied (see copy())."""
    if isinstance(fill, Integer):
        return IntArray(size, fill.value)
    if isinstance(fill, Float):
        return FloatArray(size, fill.value)
    if isinstance(fill, Boolean):
        return BoolArray(size, fill.value)
    return ObjectArray(size, fill)
