package com.tylerlogic.adventofcode.year2026.solutions.day6;

import com.tylerlogic.adventofcode.year2026.Solver;

import java.io.PrintStream;
import java.util.*;

import static com.google.common.collect.Sets.intersection;
import static java.util.stream.Collectors.toSet;

public class DaySix implements Solver {
    @Override
    public void solve(Scanner in, PrintStream out) {
        List<InputLine> input = in.tokens()
                .map(InputLine::from)
                .toList();
        Set<Node> graph = createGraph(input);
        Set<Set<Node>> diagonals = findDiagonals(graph);
        assert diagonals.size() == 2 : "Must be two diagonals, impossibly got: " + diagonals;
        List<Set<Node>> diagonalsList = new ArrayList<>(diagonals);
        Set<Node> intersection = intersection(diagonalsList.get(0), diagonalsList.get(1));
        assert intersection.size() == 1 : "There must be a single center of a square, instead got: " + intersection;
        out.print(intersection.stream().findFirst().get().value());
    }

    private Set<Set<Node>> findDiagonals(Set<Node> graph) {
        Set<Node> corners = findCorners(graph);
        return corners.stream()
                .map(this::findDiagonal)
                .collect(toSet());
    }

    private Set<Node> findDiagonal(Node node) {
        Set<Node> diagonal = Set.of();
        Set<Node> next = Set.of(node);
        while (next.size() > diagonal.size()) {
            Set<Node> previous = diagonal;
            diagonal = next;
            next = advanceDiagonally(next, previous);
        }
        return diagonal;
    }

    private Set<Node> advanceDiagonally(Set<Node> next, Set<Node> previous) {
        return next.stream()
                .flatMap(node -> node.neighbors().stream())
                .filter(node -> !previous.contains(node))
                .collect(toSet());
    }

    private Set<Node> findCorners(Set<Node> graph) {
        return graph.stream()
                .filter(node -> node.neighbors().size() == 2)
                .collect(toSet());
    }

    private Set<Node> createGraph(List<InputLine> input) {
        Map<Integer, Node> lookup = new HashMap<>();
        input.forEach(line -> {
            Node source = lookup.computeIfAbsent(line.source(), Node::new);
            for (int connection : line.connections()) {
                Node neighbor = lookup.computeIfAbsent(connection, Node::new);
                source.addNeighbor(neighbor);
            }
        });
        return new HashSet<>(lookup.values());
    }
}