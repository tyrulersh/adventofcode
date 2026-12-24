package com.tylerlogic.adventofcode.year2026.solutions.day5.commands;

import lombok.RequiredArgsConstructor;

import static java.lang.Integer.parseInt;
import static java.util.regex.Pattern.compile;

@RequiredArgsConstructor
public class Divide implements Command {
    private final int divisor;

    @Override
    public int apply(int n) {
        return n / divisor;
    }

    public static ParserChainComponent parser() {
        return new ParserChainComponent(
                compile("^\\[/(?<divisor>\\d)]$"),
                matcher -> new Divide(parseInt(matcher.group("divisor"))));
    }

    @Override
    public String toString() {
        return "[/" + divisor + "]";
    }
}
