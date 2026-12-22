package com.tylerlogic.adventofcode.year2026.solutions;

import com.tylerlogic.adventofcode.year2026.Solver;
import lombok.RequiredArgsConstructor;

import java.io.PrintStream;
import java.util.Scanner;
import java.util.Set;
import java.util.function.Predicate;
import java.util.stream.IntStream;
import java.util.stream.Stream;

import static java.util.stream.Collectors.joining;
import static java.util.stream.Collectors.toSet;

@RequiredArgsConstructor
public class DayFour implements Solver {
    private static final char WILD = '?';
    private static final Predicate<Character> IS_WILD = c -> WILD == c;

    private final boolean collapseLines;

    @Override
    public void solve(Scanner in, PrintStream out) {
        Stream<String> tokens = collapseLines ? Stream.of(in.tokens().collect(joining())) : in.tokens();
        int sum = tokens
                .mapToInt(this::shortestInstructionLength)
                .sum();
        out.print(sum);
    }

    private int shortestInstructionLength(String barcode) {
        for (int i = 1; i < barcode.length(); i++) {
            if (hasInstructionOfSize(barcode, i)) {
                return i;
            }
        }
        return barcode.length();
    }

    private boolean hasInstructionOfSize(String barcode, int n) {
        for (int offset = 0; offset < n; offset++) {
            Set<Character> fibers = IntStream.iterate(offset, i -> i < barcode.length(), i -> i + n)
                    .mapToObj(barcode::charAt)
                    .filter(IS_WILD.negate())
                    .collect(toSet());
            if (fibers.size() > 1) {
                return false;
            }
        }
        return true;
    }
}
