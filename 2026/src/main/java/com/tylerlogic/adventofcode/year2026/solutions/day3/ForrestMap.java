package com.tylerlogic.adventofcode.year2026.solutions.day3;

import lombok.Getter;
import lombok.Value;

import java.util.*;

import static java.util.stream.Collectors.toSet;

@Value
public class ForrestMap {
    char treeSymbol;
    char[][] forrest;
    @Getter(lazy = true)
    Set<Point> trees = findTrees();

    public Optional<Square> isSquare(Point point, Point rotation) {
        Set<Point> points = new HashSet<>();
        Point p = point, r = rotation;
        for (int i = 0; i < 4; i++, p = p.translate(r), r = r.rotate90()) {
            points.add(p);
        }
        Set<Point> validPoints = points.stream()
                .filter(this::contains)
                .filter(x -> isTree(symbolAt(x)))
                .collect(toSet());
        return validPoints.size() == 4 ? Optional.of(new Square(validPoints)) : Optional.empty();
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

    private char symbolAt(Point p) {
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

        public Square(Set<Point> pointsSet) {
            assert pointsSet.size() == 4;
            List<Point> points = pointsSet.stream().sorted().toList();
            tl = points.get(0);
            tr = points.get(1);
            bl = points.get(2);
            br = points.get(3);
        }
    }

    public record Point(int x, int y) implements Comparable<Point> {
        private static final Comparator<Point> NATURAL_COMPARATOR = Comparator.comparingInt(Point::x).thenComparing(Point::y);

        Point translate(int a, int b) {
            return new Point(x+a, y+b);
        }

        Point translate(Point p) {
            return translate(p.x, p.y);
        }

        Point rotate90() {
            return new Point(-1*y, x);
        }

        @Override
        public int compareTo(Point that) {
            return NATURAL_COMPARATOR.compare(this, that);
        }
    }
}
