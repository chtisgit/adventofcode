import sys
import math
import re

class Ex4:
    def __init__(self):
        self.count_part1=0
        self.verylongbarcode=''

    def count_known(subcode):
        return len(set(filter(lambda c: c!='?',subcode)))

    def min_code_repr_len(self,code):
        for mod in range(1,len(code)):
            possible=True
            for partidx in range(mod):
                subcode=code[partidx::mod]
                known=Ex4.count_known(subcode)
                #print("mod=%d subcode=%s known=%d" %(mod,subcode,known))
                if known > 1:
                    possible=False
                    break
            if possible:
                return mod
        return len(code)

    def add_code(self,code):
        self.verylongbarcode+=code
        self.count_part1 += self.min_code_repr_len(code)

    def part1(self):
        return self.count_part1

    def part2(self):
        return self.min_code_repr_len(self.verylongbarcode)

if __name__ == "__main__":
    ex4=Ex4()
    with open(sys.argv[1]) as f:
        for line in f:
            ex4.add_code(line.strip())
        print("part 1: ", ex4.part1())
        print("part 2: ", ex4.part2())
