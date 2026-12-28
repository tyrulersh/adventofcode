package com.tylerlogic.adventofcode.year2026.solutions.day6;

import lombok.Value;
import lombok.experimental.Accessors;

import java.util.List;
import java.util.Scanner;

@Value
@Accessors(fluent = true)
public class Plane {
    Point p1;
    Point p2;
    Point p3;

    public static Plane parse(String s) {
        Scanner in = new Scanner(s);
        List<Point> points = in.tokens().map(Point::parse).toList();
        assert points.size() == 3;
        return new Plane(points.get(0), points.get(1), points.get(2));
    }
}
