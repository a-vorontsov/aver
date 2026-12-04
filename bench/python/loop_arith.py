from common import out

total = 0
for i in range(500000000):
    total = total + i % 7
out(total)
