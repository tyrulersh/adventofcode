package com.tylerlogic.adventofcode.year2026.solutions;

import com.google.common.base.Suppliers;
import com.tylerlogic.adventofcode.year2026.Solver;
import lombok.RequiredArgsConstructor;
import lombok.Value;

import java.io.PrintStream;
import java.util.*;
import java.util.function.Supplier;
import java.util.stream.Collectors;
import java.util.stream.Stream;

@RequiredArgsConstructor
public class DayTwo implements Solver {
    private final String waypoints;
    private final Optional<Comparator<Character>> programSorter;
    private final Supplier<Map<Path, Integer>> mapSupplier = Suppliers.memoize(this::resolvesAllDistances);

    @Override
    public void solve(Scanner in, PrintStream out) {
        int distance = 0;
        Stream<Character> programInput = (waypoints.charAt(0) + in.next()).chars()
                .mapToObj(c -> (char) c);
        if (programSorter.isPresent()) {
            programInput = programInput.sorted(programSorter.get());
        }
        char[] program = programInput
                .map(String::valueOf)
                .collect(Collectors.joining())
                .toCharArray();
        for (int i = 0, j = 1; j < program.length; i++, j++) {
            distance += mapSupplier.get().get(new Path(program[i], program[j]));
        }
        out.print(distance);
    }

    private Map<Path, Integer> resolvesAllDistances() {
        Map<Path, Integer> distances = new HashMap<>();
        String doubleWays = waypoints + waypoints;
        char[] chars = doubleWays.toCharArray();
        for (char source : chars) {
            for (char destination : chars) {
                int sourceI = doubleWays.indexOf(source);
                int distance = doubleWays.substring(sourceI + 1).indexOf(destination) + 1;
                distances.put(new Path(source, destination), distance);
            }
        }
        return distances;
    }

    @Value
    private static class Path {
        char source;
        char destination;
    }
}
