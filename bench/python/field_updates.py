from common import out


class Point(object):
    __slots__ = ("x", "y")

    def __init__(self):
        self.x = 0
        self.y = 0


p = Point()
for _ in range(300000000):
    p.x = p.x + 1
    p.y = p.y + p.x % 3
out(p.y)
