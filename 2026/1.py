import sys
import math

class Ex1:
    def __init__(self):
        self.dict = {}

    def add_input(self,n):
        try:
            self.dict[n]+=1
        except KeyError:
            self.dict[n]=1

    def part(self,part):
        l=list(self.dict.items())
        ops=[None,lambda x,y: x>y,lambda x,y: x<y]
        u1,v1=Ex1.find_without(l,[],ops[part])
        u2,v2=Ex1.find_without(l,[u1],ops[part])
        u3,v3=Ex1.find_without(l,[u1,u2],ops[part])
        return u1*u2*u3

    def find_without(arr,without,operateur):
        maxval=0
        maxind=math.nan
        for (u,v) in arr:
            if u not in without and (math.isnan(maxind) or operateur(v,maxval)):
                maxval=v
                maxind=u
        return (maxind,maxval)

if __name__ == "__main__":
    ex1=Ex1()
    with open(sys.argv[1]) as f:
        for line in f:
            try:
                ex1.add_input(int(line))
            except ValueError:
                pass
        print("part 1: ", ex1.part(1))
        print("part 2: ", ex1.part(2))

