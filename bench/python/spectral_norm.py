from common import out, newton_sqrt


def eval_a(i, j):
    return 1.0 / ((i + j) * (i + j + 1.0) / 2.0 + i + 1.0)


def times(v, u, n):
    for i in range(n):
        fi = float(i)
        s = 0.0
        for j in range(n):
            s = s + eval_a(fi, float(j)) * u[j]
        v[i] = s


def times_transposed(v, u, n):
    for i in range(n):
        fi = float(i)
        s = 0.0
        for j in range(n):
            s = s + eval_a(float(j), fi) * u[j]
        v[i] = s


def times_at_a(v, u, tmp, n):
    times(tmp, u, n)
    times_transposed(v, tmp, n)


n = 3000
u = [1.0] * n
v = [0.0] * n
tmp = [0.0] * n
for _ in range(10):
    times_at_a(v, u, tmp, n)
    times_at_a(u, v, tmp, n)
vbv = vv = 0.0
for i in range(n):
    vbv = vbv + u[i] * v[i]
    vv = vv + v[i] * v[i]
out(newton_sqrt(vbv / vv))
