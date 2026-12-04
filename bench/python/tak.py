from common import out


def tak(x, y, z):
    if y < x:
        return tak(tak(x - 1, y, z), tak(y - 1, z, x), tak(z - 1, x, y))
    return z


total = 0
for _ in range(20):
    total += tak(24, 16, 8)
out(total)
