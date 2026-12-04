from common import out


def run(code, regs):
    pc = 0
    while True:
        op, a, b, c = code[pc * 4:pc * 4 + 4]
        pc += 1
        if op == 0:
            regs[a] = b
        elif op == 1:
            regs[a] = regs[b] + regs[c]
        elif op == 2:
            regs[a] = regs[a] - b
        elif op == 3:
            if regs[a] != 0:
                pc = b
        elif op == 4:
            regs[a] = regs[b] % regs[c]
        else:
            return


code = [0, 0, 30000000, 0, 0, 1, 0, 0, 0, 2, 7, 0, 4, 3, 0, 2,
        1, 1, 1, 3, 2, 0, 1, 0, 3, 0, 3, 0, 5, 0, 0, 0]
regs = [0] * 4
run(code, regs)
out(regs[1])
