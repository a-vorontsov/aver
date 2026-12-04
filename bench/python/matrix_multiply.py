from common import out

n = 500
a = [[float(i) - float(j) * 0.5 for j in range(n)] for i in range(n)]
b = [[float(i) * 0.25 + float(j) for j in range(n)] for i in range(n)]
c = [[0.0] * n for _ in range(n)]
for i in range(n):
    ai = a[i]
    for j in range(n):
        s = 0.0
        for k in range(n):
            s = s + ai[k] * b[k][j]
        c[i][j] = s
trace = 0.0
for i in range(n):
    trace = trace + c[i][i]
out(trace)
out(c[0][n - 1])
out(c[n - 1][0])
