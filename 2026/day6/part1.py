from test_input import manual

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

while len(adj) > 1:
    border = {n for n in adj if len(adj[n]) < 4}
    adj = {n: adj[n] - border for n in adj if n not in border}

n, = adj
print(n)
