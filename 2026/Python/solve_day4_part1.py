def solve_day4_part1(text):
    min_instrs = [find_seq_len(barcode.rstrip()) for barcode in text]

    return sum(min_instrs)

def find_seq_len(barcode):
    code_len = len(barcode)

    for seq_len in range(1, code_len):
        seq_starts = range(0, code_len, seq_len)
        chunks = [barcode[0 + i:seq_len + i] for i in seq_starts]

        len_works = True

        for i in range(seq_len):
            chars = [chunk[i] for chunk in chunks if i < len(chunk)]

            match_char = chars[0]
            for char in chars:
                if match_char == '?' and char != '?':
                    match_char = char
                    continue

                if char != match_char and char != '?':
                    len_works = False

            if not len_works:
                break

        if len_works:
            return seq_len

    return code_len
