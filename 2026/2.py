import sys
import math
import re

class Ex2:
    FW="roygbv"

    def run_program(self,program,ipmax=math.inf):
        fw2=self.FW+self.FW
        pos=0
        for ip in range(min(len(program),ipmax)):
            cmd=program[ip]
            modpos=pos%len(self.FW)
            if modpos < 0:
                    modpos+=len(self.FW)
            inc = fw2[modpos:].find(cmd)
            if inc == 0 : inc=len(self.FW)
            #print("1. cmd %s inc=%d" % (cmd, inc))
            pos += inc

        return pos

    def optimize(self,program):
        best=self.run_program(program)
        program=list(program)
        run=lambda prog,n:self.run_program(''.join(prog),n)
        for i in range(len(program)):
            best_partial=run(program,i+1)

            alt=filter(lambda x: x is not None, [x if program[i]!=x and x in program[i+1:] else None for x in self.FW])
            for altcmd in alt:
                j=program.index(altcmd,i+1)
                Ex2.swap(program,i,j)
                dist=run(program,i+1)
                if dist < best_partial:
                    Ex2.swap(program,i,j)
                else:
                    best_partial=dist

        return run(program,len(program))

    def swap(prog,x,y):
        prog[x],prog[y]=prog[y],prog[x]


    
if __name__ == "__main__":
    with open(sys.argv[1]) as f:
        for line in f:
            if re.search(r'^[roygbv]+$', line) is not None:
                ex2=Ex2()
                print("part 1: ", ex2.run_program(line.strip()))
                print("part 2: ", ex2.optimize(line.strip()))
                break

