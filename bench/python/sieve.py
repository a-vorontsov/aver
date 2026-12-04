from common import out

count = 0
for _ in range(20):
    composite = [False] * 1000000
    count = 0
    for i in range(2, 1000000):
        if not composite[i]:
            count += 1
            for j in range(i + i, 1000000, i):
                composite[j] = True
out(count)
