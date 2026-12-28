package com.tylerlogic.adventofcode.year2026.solutions.day6;

import lombok.Value;
import lombok.With;

import java.util.function.Function;

import static java.lang.Integer.parseInt;

@Value
@With
public class Point {
    public static final Function<Point, Point> R90 = Point::rotate90;
    public static final Function<Point, Point> R180 = p -> p.rotate90().rotate90();
    public static final Function<Point, Point> R270 = p -> p.rotate90().rotate90().rotate90();

    int x;
    int y;

    public static Point parse(String s) {
        String[] ss = s.split(",");
        assert ss.length == 2;
        return new Point(parseInt(ss[0]), parseInt(ss[1]));
    }

    public String toString() {
        return x + "," + y;
    }

    public Point mirrorAcrossX() {
        return new Point(x, -y);
    }

    public Point rotate90() {
        return new Point(y, -x);
    }

    public Point vectorTo(Point that) {
        return new Point(that.x - x, that.y - y);
    }

    public Point translate(int x, int y) {
        return new Point(this.x + x, this.y + y);
    }

    public Point translate(Point that) {
        return translate(that.x, that.y);
    }
}
