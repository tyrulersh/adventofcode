package com.tylerlogic.adventofcode.year2026.solutions.day3;

import com.tylerlogic.adventofcode.year2026.Solver;

import java.io.PrintStream;
import java.util.*;

public class DayThree implements Solver {
    private static final char TREE_SYMBOL = '#';

    @Override
    public void solve(Scanner in, PrintStream out) {
        ForrestMap map = parse(in);
        Set<ForrestMap.Square> squares = new HashSet<>();
        for (ForrestMap.Point tree : map.getTrees()) {
            for (ForrestMap.SquareOrigin origin : ForrestMap.SquareOrigin.values()) {
                for (int size = 1; map.contains(origin.translate(tree).diagonally(size)); size++) {
                    map.isSquare(tree, size, origin).ifPresent(squares::add);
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
