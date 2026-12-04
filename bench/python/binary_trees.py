from common import out, put


class TreeNode(object):
    __slots__ = ("left", "right")

    def __init__(self, left=None, right=None):
        self.left = left
        self.right = right


def bottom_up(depth):
    if depth > 0:
        return TreeNode(bottom_up(depth - 1), bottom_up(depth - 1))
    return TreeNode()


def check(node):
    if node.left is None:
        return 1
    return 1 + check(node.left) + check(node.right)


min_depth, max_depth = 4, 16
stretch = max_depth + 1
put("stretch tree of depth "); put(stretch); put(" check: ")
out(check(bottom_up(stretch)))
long_lived = bottom_up(max_depth)
for depth in range(min_depth, max_depth + 1, 2):
    iterations = 2 ** (max_depth - depth + min_depth)
    total = 0
    for _ in range(iterations):
        total += check(bottom_up(depth))
    put(iterations); put(" trees of depth "); put(depth); put(" check: "); out(total)
put("long lived tree of depth "); put(max_depth); put(" check: ")
out(check(long_lived))
