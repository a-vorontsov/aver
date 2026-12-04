from common import out


def live_neighbours(g, size, r, c):
    count = 0
    for dr in (size - 1, size, size + 1):
        for dc in (size - 1, size, size + 1):
            if dr != size or dc != size:
                if g[(r + dr) % size][(c + dc) % size]:
                    count += 1
    return count


def step(g, nxt, size):
    for r in range(size):
        for c in range(size):
            n = live_neighbours(g, size, r, c)
            nxt[r][c] = n == 3 or (g[r][c] and n == 2)


size = 128
g = [[False] * size for _ in range(size)]
nxt = [[False] * size for _ in range(size)]
for r, c in ((63, 64), (63, 65), (64, 63), (64, 64), (65, 64)):
    g[r][c] = True
for _ in range(250):
    step(g, nxt, size)
    step(nxt, g, size)
out(sum(1 for row in g for cell in row if cell))
