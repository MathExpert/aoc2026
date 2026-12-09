import math
from dataclasses import dataclass, field

input_name = 'aoc2026-6-input.txt'

Coord = tuple[int, int]


@dataclass
class Node:
    id: int
    cns: list[int] = field(default_factory=list)  # connections
    cds: tuple[int, int] | None = None  # coordinates


def parse_one(line: str) -> tuple[int, list[int]]:
    node_n, conns = line.split('-')
    res = int(node_n), [int(conn) for conn in conns.split(',')]
    return res


def add_get_node(graph, node_id) -> Node:
    try:
        return graph[node_id]
    except KeyError:
        new_node = Node(node_id)
        graph[node_id] = new_node
        return new_node


def parse(lines: list[str]):
    graph = dict()
    for line in lines:
        node_n, conns = parse_one(line)
        add_get_node(graph, node_n).cns.extend(conns)

        for conn in conns:
            add_get_node(graph, conn).cns.append(node_n)

    return graph


def solve1(graph, corner, steps):
    def step_rec(curr_node, prev_corners, steps_left):
        if steps_left == 0:
            return curr_node

        corner1, corner2 = [node for node in graph[curr_node].cns if node not in prev_corners]
        new_curr = list(set(graph[corner1].cns).intersection(set(graph[corner2].cns).difference(set([curr_node]))))[0]

        return step_rec(new_curr, [corner1, corner2], steps_left-1)

    res = step_rec(corner, [], steps)
    print(f'Center node: {res}')


def assign_coords(graph, corner_id: int):
    corner = graph[corner_id]
    corner.cds = (0, 0)
    
    conn1 = graph[corner.cns[0]]
    conn1.cds = (0, 1)
    conn2 = graph[corner.cns[1]]
    conn2.cds = (1, 0)

    wave_ids = set(conn1.cns + conn2.cns).difference(set([corner_id]))
    first_wave = [graph[n] for n in wave_ids]

    def new_edge_cds(node):
        if node.cds[0] == 0:
            assert node.cds[1] != 0
            return (0, node.cds[1] + 1)
        elif node.cds[1] == 0:
            assert node.cds[0] != 0
            return (node.cds[0] + 1, 0)
        else:
            assert False, f'Edge cds assign at: {node}'

    def new_cds(node1, node2):
        return (max(node1.cds[0], node2.cds[0]), max(node1.cds[1], node2.cds[1]))

    def assign_rec(wave: list[Node]):
        if len(wave) == 0:
            return

        new_wave_ids = set()
        for wave_node in wave:
            assigned = []
            for conn_id in wave_node.cns:
                conn = graph[conn_id]
                if conn.cds:
                    assigned.append(conn)
                else:
                    new_wave_ids.add(conn_id)

            if len(assigned) == 1:
                wave_node.cds = new_edge_cds(assigned[0])
            elif len(assigned) == 2:
                wave_node.cds = new_cds(*assigned)
            else:
                assert False, f'Wrong number of processed connections on wave node: {wave_node}'

        new_wave = [graph[n] for n in new_wave_ids]

        assign_rec(new_wave)

    assign_rec(first_wave)


def get_transforms(grid_size: int):
    def transpose(coord: Coord) -> Coord:
        x, y = coord
        return (y, x)

    def flip(coord: Coord, size: int, direction: str) -> Coord:
        x, y = coord
        if direction == 'x':
            return (size - 1 - x, y)
        else:
            return (x, size - 1 - y)
        
    def flip_x(c):
        return flip(c, grid_size, 'x')
    
    def flip_y(c):
        return flip(c, grid_size, 'y')
    
    return [
        lambda c: c,
        transpose,
        lambda c: flip(c, grid_size, 'x'),
        lambda c: transpose (flip_x(c)),
        lambda c: flip_y(c),
        lambda c: transpose (flip_y(c)),
        lambda c: flip_y (flip_x(c)),
        lambda c: transpose (flip_y (flip_x(c))),
    ]


def solve2(graph, size, corner_id):
    def vec_sub(c1, c2):
        x1, y1 = c1
        x2, y2 = c2
        return (x1-x2, y1-y2)
    
    def vec_add(c1, c2):
        x1, y1 = c1
        x2, y2 = c2
        return (x1+x2, y1+y2)

    def cds(n):
        return graph[n].cds

    inputs = {
        1: (47, 30),
        2: (29, 59),
        3: (56, 35),
    }

    assign_coords(graph, corner_id)

    relations = {(1,2): vec_sub(inputs[1], inputs[2])}

    for t_id, t in enumerate(get_transforms(size)):
        for (n1, n2), relation in relations.items():
            if vec_sub(t(cds(n1)), t(cds(n2))) == relation:
                print(f'Transform {t_id} works?')

                origin = vec_sub(inputs[n1], t(cds(n1)))
                print(f'Origin: {origin}')
                print(f'Node {n1}: {graph[n1]}, transformed_cds={vec_add(origin, t(cds(n1)))}, input_cds={inputs[n1]}')

                print(f'Answer for node 2026: {vec_add(t(cds(2026)), origin)}')


def main():
    with open(input_name, 'r') as f:
        lines = [l.strip() for l in f.readlines()]

    graph = parse(lines)
    total = len(graph)
    side = int(math.sqrt(total))
    steps = math.floor(side / 2)

    print(f'total={total}, side={side}, steps={steps}')

    corner_id: int = next(node for node in range(1, total) if len(graph[node].cns) == 2)
    print(f'Corner: id={corner_id}, {corner_id}')

    solve1(graph, corner_id, steps)
    solve2(graph, side, corner_id)


if __name__ == '__main__':
    res = main()
