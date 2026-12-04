from common import out


def add(a, b):
    return a + b


total = 0
for i in range(200000000):
    total = add(total, i)
out(total)
