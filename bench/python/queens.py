from common import out


class Board(object):
    def __init__(self):
        self.free_rows = [True] * 8
        self.free_maxs = [True] * 16
        self.free_mins = [True] * 16
        self.queen_rows = [-1] * 8


def get_row_column(b, r, c):
    return b.free_rows[r] and b.free_maxs[c + r] and b.free_mins[c - r + 7]


def set_row_column(b, r, c, v):
    b.free_rows[r] = v
    b.free_maxs[c + r] = v
    b.free_mins[c - r + 7] = v


def place_queen(b, c):
    for r in range(8):
        if get_row_column(b, r, c):
            b.queen_rows[r] = c
            set_row_column(b, r, c, False)
            if c == 7:
                return True
            if place_queen(b, c + 1):
                return True
            set_row_column(b, r, c, True)
    return False


solved = 0
for _ in range(20000):
    result = True
    for _ in range(10):
        result = result and place_queen(Board(), 0)
    if result:
        solved += 1
out(solved)
