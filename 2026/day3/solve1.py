
with open("input", "r") as f:
    lines = f.readlines()
    grid = [x.strip() for x in lines]

trees = [[] for i in range(len(grid))]
for i, row in enumerate(grid):
    for j, c in enumerate(row):
        if c == "#":
            trees[i].append(j)
            
def is_square(row_idx: int, x1: int, x2: int) -> bool:
    width = x2 - x1
    if row_idx + width >= len(grid):
        return False
    return grid[row_idx+width][x1] == "#" and grid[row_idx+width][x2] == "#"

count = 0
for i, row in enumerate(trees):
    for j in range(len(row)):
        for k in range(j+1, len(row)):
            if is_square(i, row[j], row[k]):
                count += 1

print(count)
        