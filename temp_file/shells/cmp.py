import argparse

parser=argparse.ArgumentParser()
parser.add_argument("--f1",type=str,default ="")
parser.add_argument("--f2",type=str,default ="")

args=parser.parse_args()
F1=open(args.f1,'r')
F2=open(args.f2,'r')
r1=F1.readlines()
r2=F2.readlines()
F1.close()
F2.close()

R1 = [x.strip() for x in r1 if x.strip()!='']
R2 = [x.strip() for x in r2 if x.strip()!='']
s1="".join(R1)
s2="".join(R2)
L1=s1.split()
L2=s2.split()
s1="".join(L1)
s2="".join(L2)
exit(s1==s2)