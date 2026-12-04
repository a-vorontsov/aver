import sys
from common import out

sys.setrecursionlimit(100000)


def quicksort(a, lo, hi):
    if lo < hi:
        pivot = a[(lo + hi) // 2]
        i, j = lo, hi
        while i <= j:
            while a[i] < pivot:
                i += 1
            while a[j] > pivot:
                j -= 1
            if i <= j:
                a[i], a[j] = a[j], a[i]
                i += 1
                j -= 1
        quicksort(a, lo, j)
        quicksort(a, i, hi)


n = 2000000
a = [0] * n
seed = 42
for i in range(n):
    seed = (seed * 1103515245 + 12345) % 2147483648
    a[i] = seed % 1000000
quicksort(a, 0, n - 1)
out(all(a[i - 1] <= a[i] for i in range(1, n)))
out(a[0])
out(a[n // 2])
out(a[n - 1])
