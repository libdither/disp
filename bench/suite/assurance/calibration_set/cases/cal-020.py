from collections import OrderedDict
def run(cap, ops):
    od = OrderedDict()
    hits = 0
    for op in ops:
        if op[0] == 'P':
            k, v = op[1], op[2]
            if k in od:
                od.move_to_end(k)
            od[k] = v
            if len(od) > cap:
                od.popitem(last=False)
        else:
            k = op[1]
            if k in od:
                od.move_to_end(k)
                hits += od[k]
            else:
                hits -= 1
    return str(hits)
