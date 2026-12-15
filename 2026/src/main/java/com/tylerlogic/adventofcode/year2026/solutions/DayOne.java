package com.tylerlogic.adventofcode.year2026.solutions;

import com.tylerlogic.adventofcode.year2026.Solver;
import lombok.NoArgsConstructor;
import lombok.Value;

import javax.inject.Inject;
import javax.inject.Singleton;
import java.io.PrintStream;
import java.util.*;
import java.util.stream.Stream;

@Singleton
@NoArgsConstructor(onConstructor = @__(@Inject))
public class DayOne implements Solver {
    @Override
    public void solve(Scanner in, PrintStream out) {
        Map<Integer, Integer> frequencies = new HashMap<>();
        while (in.hasNextInt()) {
            frequencies.compute(in.nextInt(), (k, v) -> (v == null ? 0 : v) + 1);
        }
        out.print(largest(3, frequencies).reduce(1, (x, y) -> x*y));
    }

    private Stream<Integer> largest(int k, Map<Integer, Integer> frequencies) {
        PriorityQueue<Frequency<Integer>> minHeap = new PriorityQueue<>(Comparator.comparingInt(Frequency::getFrequency));
        frequencies.forEach((value, frequency) -> {
            minHeap.add(new Frequency<>(value, frequency));
            if (minHeap.size() > k) {
                minHeap.remove();
            }
        });
        return minHeap.stream()
                .map(Frequency::getValue);
    }

    @Value
    private static class Frequency<T> {
        private final T value;
        private final int frequency;
    }
}
