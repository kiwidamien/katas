def load_example(n:int) -> [str]:
    return open('inputs/day03_example.txt').read().split('\n\n')[n].split()


def load_my_problem() -> [str]:
    return open('inputs/day03.txt').read().split()


def find_hash_locations(lines: [str]) -> set[(int, int)]:
    return {
        (row, col) 
        for row, line in enumerate(lines)
        for col, char in enumerate(line)
        if char == '#'
    }

def upper_right_candidates(loc: (int, int), grid: set[(int, int)]) -> [(int, int)]:
    (_, col) = loc
    return [
        (row_prime, col_prime)
        for row_prime, col_prime in grid
        if col_prime >col
    ]


def upper_candidates(grid: set[(int, int)]) -> [(int, int)]:
    return sum([[(loc, candidate) for candidate in upper_right_candidates(loc, grid)] for loc in grid], [])


def _corner_candidates(upper_left, upper_right) -> set[(int, int)]:
    (vy, vx) = (upper_right[0] - upper_left[0], upper_right[1] - upper_left[1])
    lower_left = (upper_left[0] + vx, upper_left[1] - vy)
    lower_right = (upper_right[0] + vx, upper_right[1] - vy)
    return {upper_left, upper_right, lower_left, lower_right}


def corner_candidates(grid) -> [set[(int, int)]]:
    return [_corner_candidates(*cnr) for cnr in upper_candidates(grid)]


def count_rotated_squares(grid):
    return len({tuple(sorted(candidate)) for candidate in corner_candidates(grid) if candidate <= grid})