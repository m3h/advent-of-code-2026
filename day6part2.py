#!/usr/bin/env python3
from collections import defaultdict

def isNeighbour(p1, p2):
    d = abs(p2[0] - p1[0]) + abs(p2[1] - p1[1])
    return d == 1

def emptyNeighbours(p, pToN):
    ds = [(0, 1), (0, -1), (1, 0), (-1, 0)]
    ns = [(p[0] + d[0], p[1] + d[1]) for d in ds]
    return [n for n in ns if n[0] >= 0 and n[1] >= 0 and n not in pToN]

def solve(g):
    cornerPieces = [n for n in g if len(g[n]) == 2]
    assert len(cornerPieces) == 4

    start = cornerPieces[0]

    frontier = [start]
    nToP = {}
    pToN = {}
    while frontier:
        nToP, pToN = addRow(g, frontier, nToP, pToN)
        printMap(pToN)
        frontier = list({n for added in nToP for n in g[added] if n not in nToP})

    maxRow = max(p[0] for p in pToN)
    maxCol = max(p[1] for p in pToN)

    print(maxRow, maxCol)

    for _ in range(2):
        pToN = flipVertical(pToN, maxRow, maxCol)
        for _ in range(2):
            pToN = flipHorizontal(pToN, maxRow, maxCol)
            for _ in range(4):
                pToN = rotate(pToN, maxRow, maxCol)

                printMap(pToN)
                if (ans := check(pToN)) is not None:
                    return ans
    raise Exception("Ans not found")

def check(pToN):

    one_uncorrected = [p for p, n in pToN.items() if n == 1]
    assert len(one_uncorrected) == 1
    one_uncorrected = one_uncorrected[0]

    # e1 = 11,20
    # e2 = 10,22
    # e3 = 12,20
    # en = 7
    e1 = 47,30
    e2 = 29,59
    e3 = 56,35
    en = 2026

    cr = one_uncorrected[0] - e1[0]
    cc = one_uncorrected[1] - e1[1]

    one = cr+e1[0], cc+e1[1]
    two = cr+e2[0], cc+e2[1]
    three = cr + e3[0], cc + e3[1]

    if pToN.get(one) == 1 and pToN.get(two) == 2 and pToN.get(three) == 3:
        for p, n in pToN.items():
            if n == en:
                return p[0] - cr, p[1] - cc
        raise Exception("Not found!")
    return None

def printMap(pToN):
    maxRow = max(p[0] for p in pToN)
    maxCol = max(p[1] for p in pToN)

    print()
    for row in range(maxRow+1):
        for col in range(maxCol+1):
            if (n := pToN.get((row, col))) is not None:
                c = str(n)
            else:
                c = ' '
            print(c, end='')
        print()
    print()


def addRow(g, frontier, nToP, pToN):
    if not frontier:
        return nToP, pToN
    if not nToP:
        assert not pToN
        assert len(frontier) == 1
        f = frontier[0]
        return addRow(g, frontier[1:], {f: (0, 0)}, {(0, 0): f})

    f = frontier[0]
    assert f not in nToP

    fixedNeighbourNodes = [n for n in g[f] if n in nToP]
    possiblePositions = set.intersection(*[set(emptyNeighbours(nToP[fn], pToN)) for fn in fixedNeighbourNodes])


    for pp in possiblePositions:
        ans = addRow(g, frontier[1:], nToP | {f: pp}, pToN | {pp: f})
        if ans is not None:
            return ans
    return None

def rotate(pToN, maxRow, maxCol):
    return {(p[1], maxRow - p[0]): n for p, n in pToN.items() }

def flipVertical(pToN, maxRow, maxCol):
    return {(p[0], maxCol - p[1]): n for p, n in pToN.items()}

def flipHorizontal(pToN, maxRow, maxCol):
    return {(maxRow - p[0], p[1]): n for p, n in pToN.items()}

def middle(pToN):
    minRow, minCol = float('inf'), float('inf')
    maxRow, maxCol = -float('inf'), -float('inf')

    for p in pToN:
        r, c = p
        minRow = min(minRow, r)
        minCol = min(minCol, c)
        maxRow = max(maxRow, r)
        maxCol = max(maxCol, c)

    mr = ((maxRow - minRow) // 2) + minRow
    mc = ((maxCol - minCol) // 2) + minCol

    m = mr, mc
    return pToN[m]

def main():

    g = defaultdict(set)
    rem = set()
    with open("inputs/day6") as f:
        for line in f:
            line = line.strip()
            if not line:
                continue
            label, edges = line.split("-")
            edges = edges.split(",")
            label = int(label)
            edges = list(map(int, edges))
            print(label, edges)

            for e in edges:
                g[label].add(e)
                g[e].add(label)

                rem.add((label, e))
                rem.add((e, label))
    print(g)
    ans = solve(g)
    
    print('ans', ans)
            
if __name__ == "__main__":
    main()
