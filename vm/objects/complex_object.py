from rpython.rlib.debug import make_sure_not_resized
from rpython.rlib.unroll import unrolling_iterable

from primitive_object import PrimitiveObject
from boolean import wrap_bool
from null import NULL

# Structs with up to this many fields store them as attributes of the object
# itself (one allocation, no bounds checks); larger ones use a list.
MAX_INLINE_FIELDS = 8


class ComplexObject(PrimitiveObject):
    """A struct value. Fields are addressed by index; see new_struct()."""
    _attrs_ = []  # RPython: required because the subclasses declare _attrs_

    def type_name(self):
        return "object"

    def field_count(self):
        raise NotImplementedError

    def get_value_at(self, index):
        raise NotImplementedError

    def set_value_at(self, index, value):
        raise NotImplementedError

    def get_string(self):
        parts = [self.get_value_at(i).get_string() for i in range(self.field_count())]
        return "{" + ",".join(parts) + "}"

    # Structs are mutable references (assignment aliases them), so == compares
    # identity rather than contents.
    def eq(self, rhs):
        return wrap_bool(self is rhs)

    def neq(self, rhs):
        return wrap_bool(self is not rhs)


def _make_inline_struct_class(size):
    """A ComplexObject subclass with `size` fields named f0, f1, ... The
    index loops are unrolled at translation time; in a JIT trace the field
    index is a constant, so an access compiles to a single field load."""
    names = ["f%d" % i for i in range(size)]
    fields = unrolling_iterable(list(enumerate(names)))

    class InlineStruct(ComplexObject):
        _attrs_ = names

        def __init__(self):
            for i, name in fields:
                setattr(self, name, NULL)

        def field_count(self):
            return size

        def get_value_at(self, index):
            for i, name in fields:
                if i == index:
                    return getattr(self, name)
            assert False, "struct field index out of range"

        def set_value_at(self, index, value):
            assert isinstance(value, PrimitiveObject)
            for i, name in fields:
                if i == index:
                    setattr(self, name, value)
                    return
            assert False, "struct field index out of range"

    InlineStruct.__name__ = "InlineStruct%d" % size
    return InlineStruct


_INLINE_CLASSES = unrolling_iterable(
    [(size, _make_inline_struct_class(size)) for size in range(MAX_INLINE_FIELDS + 1)])


class ListStruct(ComplexObject):
    """A struct with more than MAX_INLINE_FIELDS fields."""
    _immutable_fields_ = ["fields"]

    def __init__(self, size):
        self.fields = [NULL] * size
        make_sure_not_resized(self.fields)

    def field_count(self):
        return len(self.fields)

    def get_value_at(self, index):
        assert index >= 0 and index < len(self.fields)
        return self.fields[index]

    def set_value_at(self, index, value):
        assert isinstance(value, PrimitiveObject)
        assert index >= 0 and index < len(self.fields)
        self.fields[index] = value


def new_struct(size):
    """A struct with `size` fields, all null."""
    for n, cls in _INLINE_CLASSES:
        if n == size:
            return cls()
    return ListStruct(size)
