from common import out


class PermState(object):
    def __init__(self):
        self.count = 0
        self.v = [0] * 6


def swap(s, i, j):
    s.v[i], s.v[j] = s.v[j], s.v[i]


def permute(s, n):
    s.count += 1
    if n != 0:
        n1 = n - 1
        permute(s, n1)
        for i in range(n1, -1, -1):
            swap(s, n1, i)
            permute(s, n1)
            swap(s, n1, i)


total = 0
for _ in range(10000):
    s = PermState()
    permute(s, 6)
    total += s.count
out(total)
