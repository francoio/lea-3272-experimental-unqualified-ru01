"""Contrôle indépendant des valeurs binaires finies de la sonde."""
from fractions import Fraction as F
from pathlib import Path
import sys

def exponent(x):
    k = x.numerator.bit_length() - x.denominator.bit_length()
    return k if x >= F(2)**k else k-1

def read(path):
    lines = path.read_text().splitlines()
    value, absolute, relative = map(float.fromhex, lines[:3])
    pairs = [tuple(F(float.fromhex(t)) for t in line.split()) for line in lines[3:]]
    if not pairs:
        raise ValueError(path)
    total = sum(x*y for x,y in pairs)
    remainder = abs(total-F(value))
    bound = exponent(remainder)+1 if remainder else float('-inf')
    rel = bound-exponent(abs(total)) if total else float('-inf')
    print(path.name, 'somme', total, 'reste', remainder, 'exposants',bound,rel)
    return value == float(total) and (absolute,relative)==(bound,rel)

root = Path(sys.argv[1])
results = [read(root/f'{tag}.{key}.hex') for tag in ('original','inverse')
           for key in ('quadratic.trace','trace.rounding')]
for tag in ("original","inverse"):
    data = [F(float.fromhex(t)) for t in (root/(tag+".science")).read_text().splitlines()]
    if len(data)!=40: raise ValueError("dimensions")
    a,b,c,d = data[:4]
    for i in range(12):
        x,y = data[4+i],data[16+i]
        q = a*x*x+(b+c)*x*y+d*y*y
        print(tag,i+1,"forme",float(q),"ecart signe",float(data[28+i]-q))
sys.exit(0 if all(results) else 1)
