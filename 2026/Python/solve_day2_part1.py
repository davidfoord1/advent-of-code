def solve_day2_part1(text):
    light_seq = "rogybv"
    no_of_colours = len(light_seq)

    text = text[0].rstrip()

    pos = 1
    steps = 0

    for colour in text:
        next_pos = light_seq.index(colour) + 1

        steps_to_next = next_pos - pos

        if steps_to_next < 1:
            steps_to_next += no_of_colours

        steps += steps_to_next
        pos = next_pos

    return steps
