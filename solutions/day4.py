def match(pat, instr):
    for i in range(len(pat)):
        j = i % len(instr)
        if pat[i] != '?' and instr[j] == '?':
            instr[j] = pat[i]
        elif pat[i] == '?' and instr[j] != '?':
            pat[i] = instr[j]
        elif pat[i] != '?' and instr[j] != '?' and pat[i] != instr[j]:
            return False
        
    return True

def shortest_instructions(pat):
    for n in range(1, len(pat) + 1):
        instr = ['?'] * n
        if match(list(pat), instr):
            return n

puzzle_input = [list(line.strip()) for line in open('data/Day4.txt').readlines()]

# Part 1
result1 = sum(shortest_instructions(pat) for pat in puzzle_input)
print(f"Part 1: {result1}")

# Part 2
result2 = shortest_instructions(sum(puzzle_input, []))
print(f"Part 2: {result2}")