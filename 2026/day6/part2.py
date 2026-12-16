from input import manual

adj = {}

def link(a, b):
    if a not in adj:
        adj[a] = {b}
    else:
        adj[a] |= {b}

for (n, l) in manual:
    for m in l:
        link(n, m)
        link(m, n)

# choose a bottom left corner and clockwise direction and get oriented
# layers each starting at its bottom left corner
layers = []
tmp = adj
while len(tmp) > 1:
    border = {n for n in tmp if len(tmp[n]) < 4}
    if not layers:
        first = [n for n in border if len(tmp[n]) < 3][0]
        second, _, = tmp[first] & border
    else:
        first, = adj[layers[-1][1]] & border
        second, = adj[layers[-1][2]] & border
    l = [first, second]
    for _ in range(len(border) - 2):
        next, = tmp[l[-1]] & border - {l[-2]}
        l += [next]
    tmp = {n: tmp[n] - border for n in tmp if n not in border}
    layers += [l]

# restore indices in the chosen orientation
idx = {}
for i, l in enumerate(layers):
    n = (len(l) + 4) // 4
    for j in range(n - 1):
        idx[l[(n-1)*0 + j]] = (i, i+j)
    for j in range(n - 1):
        idx[l[(n-1)*1 + j]] = (i+j, i+n-1)
    for j in range(n - 1):
        idx[l[(n-1)*2 + j]] = (i+n-1, i+n-1-j)
    for j in range(n - 1):
        idx[l[(n-1)*3 + j]] = (i+n-1-j, i)

remap = {
    1: (47, 30),
    2: (29, 59),
    3: (56, 35),
}

di1, dj1 = idx[2][0] - idx[1][0], idx[2][1] - idx[1][1]
dx1, dy1 = remap[2][0] - remap[1][0], remap[2][1] - remap[1][1]
di2, dj2 = idx[3][0] - idx[1][0], idx[3][1] - idx[1][1]
dx2, dy2 = remap[3][0] - remap[1][0], remap[3][1] - remap[1][1]

# we need to solve the system
#   di1*eix + dj1*ejx = dx1
#   di2*eix + dj2*ejx = dx2
#   di1*eiy + dj1*ejy = dy1
#   di2*eiy + dj2*ejy = dy2

D = di1*dj2 - di2*dj1
eix, ejx = (dx1*dj2 - dx2*dj1)//D, (di1*dx2 - di2*dx1)//D
eiy, ejy = (dy1*dj2 - dy2*dj1)//D, (di1*dy2 - di2*dy1)//D

x = remap[1][0] + (idx[2026][0] - idx[1][0])*eix + (idx[2026][1] - idx[1][1])*ejx
y = remap[1][1] + (idx[2026][0] - idx[1][0])*eiy + (idx[2026][1] - idx[1][1])*ejy

print(f"{x},{y}")
