from math import prod

# ids -> freq table -> pick top 3


def main(f_path):
    with open(f_path) as f:
        ids = tuple(int(line.split()[0]) for line in f)
        freq_table = gen_freq_table(ids)

        highest_3 = sort_freq_table(freq_table)[:3]
        least_3 = sort_freq_table(freq_table)[-3:]
        part1_res = prod(id for id, _ in highest_3)
        part2_res = prod(id for id, _ in least_3)

        print(f"Part 1: {part1_res}\nPart 2: {part2_res}")


def gen_freq_table(id_t):
    """
    Frequency table for each id.
    """
    freq_table = {}
    for id in id_t:
        count = freq_table.get(id, 0) + 1
        freq_table[id] = count

    return freq_table


def sort_freq_table(freq_table):
    """
    Sorts the frequencies in descending order.
    """

    sorted_counts = sorted(freq_table.items(), key=lambda tup: tup[1], reverse=True)
    return sorted_counts


main("advent_of_code/2026/day_one/input.txt")
