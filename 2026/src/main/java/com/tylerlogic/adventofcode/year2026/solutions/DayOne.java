package com.tylerlogic.adventofcode.year2026.solutions;

import com.tylerlogic.adventofcode.year2026.Solver;
import lombok.RequiredArgsConstructor;
import lombok.Value;

import javax.inject.Inject;
import java.io.PrintStream;
import java.util.*;
import java.util.stream.Stream;

@RequiredArgsConstructor(onConstructor = @__(@Inject))
public class DayOne implements Solver {
    private final boolean maxItems;

    @Override
    public void solve(Scanner in, PrintStream out) {
        Map<Integer, Integer> frequencies = new HashMap<>();
        while (in.hasNextInt()) {
            frequencies.compute(in.nextInt(), (k, v) -> (v == null ? 0 : v) + 1);
        }
        out.print(largest(3, frequencies).reduce(1, (x, y) -> x*y));
    }

    private Stream<Integer> largest(int k, Map<Integer, Integer> frequencies) {
        Comparator<Frequency<Integer>> comparator = Comparator.comparingInt(Frequency::getFrequency);
        PriorityQueue<Frequency<Integer>> heap = new PriorityQueue<>(maxItems ? comparator : comparator.reversed());
        frequencies.forEach((value, frequency) -> {
            heap.add(new Frequency<>(value, frequency));
            if (heap.size() > k) {
                heap.remove();
            }
        });
        return heap.stream()
                .map(Frequency::getValue);
    }

    @Value
    private static class Frequency<T> {
        private final T value;
        private final int frequency;
    }
}
