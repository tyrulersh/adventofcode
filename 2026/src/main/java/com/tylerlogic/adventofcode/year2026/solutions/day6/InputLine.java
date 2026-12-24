package com.tylerlogic.adventofcode.year2026.solutions.day6;

import lombok.Builder;
import lombok.Value;
import lombok.experimental.Accessors;

import java.util.Arrays;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static java.lang.Integer.parseInt;

@Value
@Builder
@Accessors(fluent = true)
public class InputLine {
    private static final Pattern PARSE_PATTERN = Pattern.compile("^(?<source>\\d+)-(?<connections>.+)$");

    int source;
    List<Integer> connections;

    public static InputLine from(String parseable) {
        Matcher matcher = PARSE_PATTERN.matcher(parseable);
        assert matcher.matches();
        return InputLine.builder()
                .source(parseInt(matcher.group("source")))
                .connections(Arrays.stream(matcher.group("connections").split(","))
                        .map(Integer::parseInt)
                        .toList())
                .build();
    }
}
