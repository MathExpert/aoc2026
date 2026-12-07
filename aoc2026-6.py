import math
from collections import defaultdict

input_name = 'aoc2026-6-input.txt'


def parse_one(line: str) -> tuple[int, list[int]]:
    node_n, conns = line.split('-')
    res = int(node_n), [int(conn) for conn in conns.split(',')]
    return res


def parse(lines: list[str]):
    graph = defaultdict(list)
    total = 0
    for line in lines:
        node_n, conns = parse_one(line)
        graph[node_n].extend(conns)
        for conn in conns:
            graph[conn].append(node_n)

    return graph


def solve(graph, corner, steps):
    def step_rec(curr_node, prev_corners, steps_left):
        if steps_left == 0:
            return curr_node

        corner1, corner2 = [node for node in graph[curr_node] if node not in prev_corners]
        new_curr = list(set(graph[corner1]).intersection(set(graph[corner2]).difference(set([curr_node]))))[0]

        return step_rec(new_curr, [corner1, corner2], steps_left-1)

    res = step_rec(corner, [], steps)
    return res


def main():
    with open(input_name, 'r') as f:
        lines = [l.strip() for l in f.readlines()]

    graph = parse(lines)
    total = len(graph)
    steps = math.floor(math.sqrt(total) / 2)

    print(f'total={total}, steps={steps}')
    corner = next(node for node in range(1, total) if len(graph[node]) == 2)
    res = solve(graph, corner, steps)
    return res


if __name__ == '__main__':
    res = main()
    print(res)