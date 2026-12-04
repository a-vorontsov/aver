from common import out, newton_sqrt as sqrt


class Body(object):
    __slots__ = ("x", "y", "z", "vx", "vy", "vz", "mass")

    def __init__(self, x, y, z, vx, vy, vz, mass):
        self.x, self.y, self.z = x, y, z
        self.vx, self.vy, self.vz = vx, vy, vz
        self.mass = mass


def interact(a, b, dt):
    dx = a.x - b.x
    dy = a.y - b.y
    dz = a.z - b.z
    d2 = dx * dx + dy * dy + dz * dz
    mag = dt / (d2 * sqrt(d2))
    bm = b.mass * mag
    a.vx = a.vx - dx * bm
    a.vy = a.vy - dy * bm
    a.vz = a.vz - dz * bm
    am = a.mass * mag
    b.vx = b.vx + dx * am
    b.vy = b.vy + dy * am
    b.vz = b.vz + dz * am


def move(b, dt):
    b.x = b.x + dt * b.vx
    b.y = b.y + dt * b.vy
    b.z = b.z + dt * b.vz


def kinetic(b):
    return 0.5 * b.mass * (b.vx * b.vx + b.vy * b.vy + b.vz * b.vz)


def potential(a, b):
    dx = a.x - b.x
    dy = a.y - b.y
    dz = a.z - b.z
    return a.mass * b.mass / sqrt(dx * dx + dy * dy + dz * dz)


def energy(bodies):
    e = 0.0
    for i, a in enumerate(bodies):
        e = e + kinetic(a)
        for b in bodies[i + 1:]:
            e = e - potential(a, b)
    return e


pi = 3.141592653589793
solar_mass = 4.0 * pi * pi
days = 365.24
sun = Body(0.0, 0.0, 0.0, 0.0, 0.0, 0.0, solar_mass)
jupiter = Body(4.84143144246472090, -1.16032004402742839, -0.103622044471123109,
               0.00166007664274403694 * days, 0.00769901118419740425 * days,
               -0.0000690460016972063023 * days, 0.000954791938424326609 * solar_mass)
saturn = Body(8.34336671824457987, 4.12479856412430479, -0.403523417114321381,
              -0.00276742510726862411 * days, 0.00499852801234917238 * days,
              0.0000230417297573763929 * days, 0.000285885980666130812 * solar_mass)
uranus = Body(12.8943695621391310, -15.1111514016986312, -0.223307578892655734,
              0.00296460137564761618 * days, 0.00237847173959480950 * days,
              -0.0000296589568540237556 * days, 0.0000436624404335156298 * solar_mass)
neptune = Body(15.3796971148509165, -25.9193146099879641, 0.179258772950371181,
               0.00268067772490389322 * days, 0.00162824170038242295 * days,
               -0.0000951592254519715870 * days, 0.0000515138902046611451 * solar_mass)
bodies = [sun, jupiter, saturn, uranus, neptune]

px = py = pz = None
for attr in ("vx", "vy", "vz"):
    total = getattr(sun, attr) * sun.mass
    for b in bodies[1:]:
        total = total + getattr(b, attr) * b.mass
    setattr(sun, attr, (0.0 - total) / solar_mass)

out(energy(bodies))
pairs = [(a, b) for i, a in enumerate(bodies) for b in bodies[i + 1:]]
for _ in range(200000):
    for a, b in pairs:
        interact(a, b, 0.01)
    for b in bodies:
        move(b, 0.01)
out(energy(bodies))
