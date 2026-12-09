def to_infix(ret):
    oper = ["+", "-", "*", "/"]
    real = []
    for zn in ret.split():
        if zn in oper:
            real.append(" ".join(["(", real.pop(-2), zn,  real.pop(),")"])) 
        else:
            real.append(zn)
    return real[0]


def to_postfix(ret):
    oper = ["+", "-", "*", "/"]
    real = []
    temp = []
    for zn in ret.split():
        if zn in oper:
            temp.append(zn)
        elif zn == "(":
            continue
        elif zn == ")":
            real.append(temp.pop())
        else:
            real.append(zn)
    return " ".join(real)

