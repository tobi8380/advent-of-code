from functools import reduce

with open("input", "r") as f:
    lines = f.readlines()
    lines = [int(x.strip()) for x in lines]

freq_count = [0 for _ in range(1000)]

for x in lines:
    freq_count[x] += 1

indexed_freq_count = [(i, x) for i, x in enumerate(freq_count) if x > 0]

indexed_freq_count.sort(key=lambda x: x[1])

most_frequent = [i for i, x in indexed_freq_count][-3:]

result = reduce(lambda x, y: x * y, most_frequent)
print(result)
