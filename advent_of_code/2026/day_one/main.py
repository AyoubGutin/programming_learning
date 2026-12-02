from math import prod

# ids -> freq table -> pick top 3


def main(f_path):
    with open(f_path) as f:
        ids = tuple(int(line.split()[0]) for line in f)
        id_frequency = gen_freq_table(ids)
        highest_3 = highest_k(id_frequency, 3)

        res = prod(id for id, _ in highest_3)
        print(res)


def gen_freq_table(id_t):
    """
    Frequency table for each id.
    """
    id_frequency = {}
    for id in id_t:
        count = id_frequency.get(id, 0) + 1
        id_frequency[id] = count

    return id_frequency


def highest_k(freq_table, k):
    """
    gets highest k counts in a struct.
    """
    sorted_counts = sorted(freq_table.items(), key=lambda tup: tup[1], reverse=True)
    return sorted_counts[:k]


main("advent_of_code/2026/day_one/input.txt")
