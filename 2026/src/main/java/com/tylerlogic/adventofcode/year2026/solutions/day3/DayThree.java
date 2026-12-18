package com.tylerlogic.adventofcode.year2026.solutions.day3;

import com.tylerlogic.adventofcode.year2026.Solver;
import lombok.RequiredArgsConstructor;

import java.io.PrintStream;
import java.util.*;

@RequiredArgsConstructor
public class DayThree implements Solver {
    private static final char TREE_SYMBOL = '#';

    private final boolean allowRotatedSquares;

    @Override
    public void solve(Scanner in, PrintStream out) {
        ForrestMap map = parse(in);
        Set<ForrestMap.Square> squares = new HashSet<>();
        for (ForrestMap.Point tree : map.getTrees()) {
            for (int x = 1; map.contains(tree.translate(x, 0)); x++) {
                for (int y = 0; map.contains((tree.translate(x, y))); y++) {
                    ForrestMap.Point rotation = new ForrestMap.Point(x, y);
                    map.isSquare(tree, rotation).ifPresent(squares::add);
                    if (!allowRotatedSquares) {
                        break;
                    }
                }
            }
        }
        out.print(squares.size());
    }

    private ForrestMap parse(Scanner in) {
        List<String> lines = new ArrayList<>();
        while (in.hasNext()) {
            lines.add(in.next());
        }
        char[][] forrest = new char[lines.get(0).length()][];
        for (int i = 0; i < lines.size(); i++) {
            forrest[i] = lines.get(i).toCharArray();
        }
        return new ForrestMap(TREE_SYMBOL, forrest);
    }
}
