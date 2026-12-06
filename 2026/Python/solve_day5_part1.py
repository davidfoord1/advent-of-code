def solve_day5_part1(text):
    return mash_buttons(max_presses = 3)

def mash_buttons(max_presses = float("Inf")):
    buttons = [
        lambda x: x * 6,
        lambda x: x * 10 + 4,
        lambda x: int(oct(x)[2:]),
        lambda x: x * 10 + 7,
        lambda x: x // 10,
        lambda x: x * 9,
        lambda x: int(str(x).replace('1', '9')),
        lambda x: x // 2,
        lambda x: int(str(x).replace('0', '9')),
    ]

    max_num = 9999
    visited = set()
    current_states = {0}
    press_count = 0

    while current_states and press_count < max_presses:
        next_states = set()

        for button in buttons:
            for state in current_states:
                num = button(state)

                if 0 < num <= max_num:
                    next_states.add(num)

        current_states = next_states - visited
        visited.update(current_states)

        press_count += 1

    return sum(visited)
