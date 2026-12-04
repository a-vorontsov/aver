from common import out

size = 2000
fsize = 2000.0
inside = 0
for y in range(size):
    ci = 2.0 * float(y) / fsize - 1.0
    for x in range(size):
        cr = 2.0 * float(x) / fsize - 1.5
        zr = zi = 0.0
        escaped = False
        for _ in range(50):
            tr = zr * zr - zi * zi + cr
            ti = 2.0 * zr * zi + ci
            zr, zi = tr, ti
            if zr * zr + zi * zi > 4.0:
                escaped = True
                break
        if not escaped:
            inside += 1
out(inside)
