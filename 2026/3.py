import sys
import math

class Ex3:
    def __init__(self):
        self.dict = {}
        self.map = []

    def read_map_from(self,f):
        for line in f:
            line=line.strip()
            if line != "":
                self.map.append(line)
        self.sanity_check()

    def sanity_check(self):
        if len(self.map) < 1:
            raise Exception("map empty")

        xmax=len(self.map[0])
        for line in self.map[1:]:
            if len(line) != xmax:
                raise Exception("map not rectangular")

    def is_square(self,x,y,size,rotation=0):
        return self.map[y][x+rotation] == '#' \
                and self.map[y+size-rotation][x] == '#' \
                and self.map[y+rotation][x+size] == '#' \
                and self.map[y+size][x+size-rotation] == '#'

    def count_squares(self,x,y,size,rotations):
        trans={False:0,True:1}
        return sum([trans[self.is_square(x,y,size,rot)] for rot in rotations])
          

    def part(self,part):
        count=0
        rots=[None, lambda size:[0],lambda size:range(1,size+1)]
        for y in range(len(self.map)-1):
            for x in range(len(self.map[0])-1):
                if part==1 and self.map[y][x] != '#':
                    continue

                ymax=len(self.map)-y
                xmax=len(self.map[0])-x
                for size in range(1,min(xmax,ymax)):
                    count+=self.count_squares(x,y,size,rots[part](size))
        return count

if __name__ == "__main__":
    ex3=Ex3()
    with open(sys.argv[1]) as f:
        ex3.read_map_from(f)
        print("part 1: ", ex3.part(1))
        print("part 2: ", ex3.part(2))
