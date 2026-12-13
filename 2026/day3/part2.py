from input import forest

# count squares given top left corner
def countSquares(i, j):
    if forest[i][j] != '#':
        return 0
    # iterite through possible top right corner candidates
    count = 0
    for k in range(i, len(forest)):
        for l in range(j+1, len(forest[k])):
            if forest[k][l] != '#':
                continue
            dy, dx = k - i, l - j
            if j - dy < 0 or k + dx >= len(forest):
                continue
            if forest[k + dx][l - dy] == '#' and forest[i + dx][j - dy] == '#':
                count += 1
    return count

total = 0
for i in range(len(forest)):
    for j in range(len(forest[i])):
        total += countSquares(i, j)
print(total)
