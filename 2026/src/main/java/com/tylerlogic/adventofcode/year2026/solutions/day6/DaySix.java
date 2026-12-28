package com.tylerlogic.adventofcode.year2026.solutions.day6;

import com.tylerlogic.adventofcode.year2026.Solver;
import lombok.Builder;
import lombok.NonNull;
import lombok.RequiredArgsConstructor;
import lombok.Value;
import lombok.experimental.Accessors;

import javax.inject.Inject;
import javax.inject.Singleton;
import java.io.PrintStream;
import java.util.*;
import java.util.function.Function;
import java.util.stream.Stream;

import static com.google.common.collect.Sets.intersection;
import static com.tylerlogic.adventofcode.year2026.solutions.day6.Point.*;
import static java.util.function.Function.identity;
import static java.util.stream.Collectors.toMap;
import static java.util.stream.Collectors.toSet;

@Singleton
@RequiredArgsConstructor(onConstructor = @__(@Inject))
public class DaySix implements Solver {
    private static final Set<Function<Point, Point>> GRID_SYMMETRIES =
            Stream.<Function<Point, Point>>of(identity(), Point::mirrorAcrossX)
                    .flatMap(f -> Stream.<Function<Point, Point>>of(identity(), R90, R180, R270)
                            .map(f::compose))
                    .collect(toSet());

    @Override
    public void solve(Scanner in, PrintStream out) {
        String firstLine = in.nextLine();
        Optional<InputCoordinationLine> inputCoordinationLine = Optional.ofNullable(
                InputCoordinationLine.PARSE_PATTERN.matcher(firstLine).matches()
                        ? InputCoordinationLine.from(firstLine)
                        : null);
        Stream<String> firstLineTokens =
                inputCoordinationLine.isPresent() ? Stream.empty() : new Scanner(firstLine).tokens();
        List<InputLine> input = Stream.concat(firstLineTokens, in.tokens())
                .map(InputLine::from)
                .toList();
        Set<Node> graph = createGraph(input);
        if (inputCoordinationLine.isPresent()) {
            out.print(find2026(graph, inputCoordinationLine.get()));
        } else {
            out.print(findMiddle(graph));
        }
    }

    private Point find2026(Set<Node> graph, InputCoordinationLine inputCoordinationLine) {
        Map<Node, Point> orientedNodes = orientNodes(graph);
        RelevantPoints relevantPointsSourceCoordinates = findRelevantPoints(orientedNodes, inputCoordinationLine);
        Function<Point, Point> transformation = resolveTransformation(relevantPointsSourceCoordinates, inputCoordinationLine);
        Point sourceP1P2026 = relevantPointsSourceCoordinates.p1().vectorTo(relevantPointsSourceCoordinates.target());
        return inputCoordinationLine.p1().translate(transformation.apply(sourceP1P2026));
    }

    private Map<Node, Point> orientNodes(Set<Node> graph) {
        Node root = findCorners(graph).stream().findFirst().orElseThrow();
        Map<Node, Point> grid = createInitialGrid(root);
        Set<Node> previous = root.neighbors();
        Set<Node> diagonal = advanceDiagonally(root.neighbors(), Set.of(root));
        while (!diagonal.isEmpty()) {
            grid.putAll(orientDiagonal(diagonal, grid));
            Set<Node> next = advanceDiagonally(diagonal, previous);
            previous = diagonal;
            diagonal = next;
        }
        return grid;
    }

    private Map<Node, Point> createInitialGrid(Node root) {
        Map<Node, Point> grid = new HashMap<>();
        grid.put(root, new Point(0, 0));
        List<Node> firstDiagonal = new ArrayList<>(root.neighbors());
        assert firstDiagonal.size() == 2;
        grid.put(firstDiagonal.get(0), new Point(0, 1));
        grid.put(firstDiagonal.get(1), new Point(1, 0));
        return grid;
    }

    private Map<Node, Point> orientDiagonal(Set<Node> diagonal, Map<Node, Point> current) {
        return diagonal.stream().collect(toMap(
                identity(),
                node -> {
                    Set<Node> neighborsAlreadyAssigned = node.neighbors().stream()
                            .filter(current.keySet()::contains)
                            .collect(toSet());
                    return switch (neighborsAlreadyAssigned.size()) {
                        case 1 -> coordinatesForSide(neighborsAlreadyAssigned.stream().findFirst().orElseThrow(), current);
                        case 2 -> coordinatesForIntermediary(neighborsAlreadyAssigned, current);
                        default -> throw new IllegalStateException("Expected size 1 or 2, but got set: " + neighborsAlreadyAssigned);
                    };
                }));
    }

    private Point coordinatesForSide(Node node, Map<Node, Point> current) {
        Point point = current.get(node);
        int x = point.getX();
        int y = point.getY();
        assert (x == 0 && y > 0) || (x > 0 && y == 0);
        return x == 0 ? point.translate(0, 1) : point.translate(1, 0);
    }

    private Point coordinatesForIntermediary(Set<Node> nodes, Map<Node, Point> current) {
        assert nodes.size() == 2;
        // Intermediary nodes point is the max of each of the x,y components since it's down and over.
        int x = nodes.stream()
                .map(current::get)
                .mapToInt(Point::getX)
                .max()
                .orElseThrow();
        int y = nodes.stream()
                .map(current::get)
                .mapToInt(Point::getY)
                .max()
                .orElseThrow();
        return new Point (x, y);
    }

    private RelevantPoints findRelevantPoints(Map<Node, Point> orientedNodes, InputCoordinationLine inputCoordinationLine) {
        return RelevantPoints.builder()
                .p1(orientedNodes.get(new Node(1)))
                .p2(orientedNodes.get(new Node(2)))
                .p3(orientedNodes.get(new Node(3)))
                .target(orientedNodes.get(new Node(inputCoordinationLine.target())))
                .build();
    }

    // Figure out the transformation from one orientation to another.
    private Function<Point, Point> resolveTransformation(RelevantPoints source, InputCoordinationLine inputCoordinationLine) {
        Point sourceP1P2 = source.p1().vectorTo(source.p2());
        Point sourceP1P3 = source.p1().vectorTo(source.p3());
        Point targetP1P2 = inputCoordinationLine.p1().vectorTo(inputCoordinationLine.p2());
        Point targetP1P3 = inputCoordinationLine.p1().vectorTo(inputCoordinationLine.p3());
        return GRID_SYMMETRIES.stream()
                .filter(transformation -> transformation.apply(sourceP1P2).equals(targetP1P2)
                        && transformation.apply(sourceP1P3).equals(targetP1P3))
                .findFirst()
                .orElseThrow(() -> new IllegalStateException("No transformation exists taking %s to %s and %s to %s".formatted(sourceP1P2, targetP1P2, sourceP1P3, targetP1P3)));
    }

    private int findMiddle(Set<Node> graph) {
        Set<Set<Node>> diagonals = findDiagonals(graph);
        assert diagonals.size() == 2 : "Must be two diagonals, impossibly got: " + diagonals;
        List<Set<Node>> diagonalsList = new ArrayList<>(diagonals);
        Set<Node> intersection = intersection(diagonalsList.get(0), diagonalsList.get(1));
        assert intersection.size() == 1 : "There must be a single center of a square, instead got: " + intersection;
        return intersection.stream().findFirst().get().value();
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

    @Value
    @Builder
    @Accessors(fluent = true)
    private static class RelevantPoints {
        @NonNull
        Point p1;
        @NonNull
        Point p2;
        @NonNull
        Point p3;
        @NonNull
        Point target;
    }
}