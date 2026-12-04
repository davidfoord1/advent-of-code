def solve_day4_part2(text):
    text = [line.rstrip() for line in text]
    return( find_seq_len(''.join(text))  )
