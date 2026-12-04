from common import out


class Element(object):
    __slots__ = ("val", "next")

    def __init__(self, val, next):
        self.val = val
        self.next = next


def make_list(length):
    if length == 0:
        return None
    return Element(length, make_list(length - 1))


def list_length(e):
    if e.next is None:
        return 1
    return 1 + list_length(e.next)


def is_shorter_than(x, y):
    while y is not None:
        if x is None:
            return True
        x = x.next
        y = y.next
    return False


def tail(x, y, z):
    if is_shorter_than(y, x):
        return tail(tail(x.next, y, z), tail(y.next, z, x), tail(z.next, x, y))
    return z


total = 0
for _ in range(3000):
    total += list_length(tail(make_list(15), make_list(10), make_list(6)))
out(total)
