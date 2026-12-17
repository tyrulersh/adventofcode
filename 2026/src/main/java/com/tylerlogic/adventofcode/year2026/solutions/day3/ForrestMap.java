package com.tylerlogic.adventofcode.year2026.solutions.day3;

import lombok.Getter;
import lombok.Value;

import java.util.*;
import java.util.stream.Collectors;
import java.util.stream.Stream;

@Value
public class ForrestMap {
    char treeSymbol;
    char[][] forrest;
    @Getter(lazy = true)
    Set<Point> trees = findTrees();

    public Optional<Square> isSquare(Point p, int size, SquareOrigin origin) {
        Translator translate = origin.translate(p);
        Point one = translate.horizontally(size);
        Point two = translate.vertically(size);
        Point three = translate.diagonally(size);
        boolean match = Stream.of(p, one, two, three)
                .map(this::treeAt)
                .allMatch(this::isTree);
        return match ? Optional.of(new Square(p, one, two, three)) : Optional.empty();
    }

    private Set<Point> findTrees() {
        Set<Point> result = new HashSet<>();
        for (int i = 0; i < forrest.length; i++) {
            for (int j = 0; j < forrest[0].length; j++) {
                if (isTree(forrest[i][j])) {
                    result.add(new Point(i, j));
                }
            }
        }
        return result;
    }

    private boolean isTree(char c) {
        return c == treeSymbol;
    }

    private char treeAt(Point p) {
        return forrest[p.x()][p.y()];
    }

    public boolean contains(Point p) {
        return p.x() >= 0 && p.y() >= 0 && p.x() < forrest.length && p.y() < forrest[0].length;
    }

    @Value
    public static class Square {
        Point tl;
        Point tr;
        Point bl;
        Point br;

        public Square(Point x, Point y, Point a, Point b) {
            List<Point> points = Stream.of(x, y, a, b).sorted().collect(Collectors.toList());
            tl = points.get(0);
            tr = points.get(1);
            bl = points.get(2);
            br = points.get(3);
        }
    }

    enum SquareOrigin {
        // top left
        TL(1, 1),
        // top right
        TR(-1, 1),
        // bottom right
        BR(-1, -1),
        // bottom left
        BL(1, -1);

        private Point direction;

        SquareOrigin(int x, int y) {
            direction = new Point(x, y);
        }

        public Translator translate(Point p) {
            return new Translator(p, direction);
        }
    }

    public record Point(int x, int y) implements Comparable<Point> {
        private static final Comparator<Point> NATURAL_COMPARATOR = Comparator.comparingInt(Point::x).thenComparing(Point::y);

        Point translate(int a, int b) {
            return new Point(x+a, y+b);
        }

        @Override
        public int compareTo(Point that) {
            return NATURAL_COMPARATOR.compare(this, that);
        }
    }

    @Value
    public static class Translator {
        Point point;
        Point direction;

        public Point horizontally(int size) {
            return point.translate(size*direction.x(), 0);
        }

        public Point vertically(int size) {
            return point.translate(0, size*direction.y());
        }

        public Point diagonally(int size) {
            return point.translate(size*direction.x(), size*direction.y());
        }
    }
}
