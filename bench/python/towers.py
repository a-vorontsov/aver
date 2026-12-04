from common import out


class TowerDisk(object):
    __slots__ = ("size", "next")

    def __init__(self, size):
        self.size = size
        self.next = None


class Piles(object):
    def __init__(self):
        self.piles = [None, None, None]
        self.moves = 0


def push_disk(p, disk, pile):
    top = p.piles[pile]
    if top is not None and disk.size >= top.size:
        out("Cannot put a big disk on a smaller one")
    disk.next = top
    p.piles[pile] = disk


def pop_disk_from(p, pile):
    top = p.piles[pile]
    p.piles[pile] = top.next
    top.next = None
    return top


def move_top_disk(p, frm, to):
    push_disk(p, pop_disk_from(p, frm), to)
    p.moves += 1


def move_disks(p, disks, frm, to):
    if disks == 1:
        move_top_disk(p, frm, to)
    else:
        other = 3 - frm - to
        move_disks(p, disks - 1, frm, other)
        move_top_disk(p, frm, to)
        move_disks(p, disks - 1, other, to)


total = 0
for _ in range(2000):
    p = Piles()
    for i in range(13, -1, -1):
        push_disk(p, TowerDisk(i), 0)
    move_disks(p, 13, 0, 1)
    total += p.moves
out(total)
