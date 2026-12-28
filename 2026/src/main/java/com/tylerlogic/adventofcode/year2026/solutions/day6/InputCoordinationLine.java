package com.tylerlogic.adventofcode.year2026.solutions.day6;

import lombok.Builder;
import lombok.NonNull;
import lombok.Value;
import lombok.experimental.Accessors;

import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static java.lang.Integer.parseInt;

@Value
@Builder
@Accessors(fluent = true)
public class InputCoordinationLine {
    public static final Pattern PARSE_PATTERN = Pattern.compile("Coordinates (?<p1>\\d+,\\d+) (?<p2>\\d+,\\d+) (?<p3>\\d+,\\d+) Find (?<search>\\d+)");

    @NonNull
    Point p1;
    @NonNull
    Point p2;
    @NonNull
    Point p3;
    int target;

    public static InputCoordinationLine from(String parseable) {
        Matcher matcher = PARSE_PATTERN.matcher(parseable);
        assert matcher.matches();
        return builder()
                .p1(Point.parse(matcher.group("p1")))
                .p2(Point.parse(matcher.group("p2")))
                .p3(Point.parse(matcher.group("p3")))
                .target(parseInt(matcher.group("search")))
                .build();
    }
}
