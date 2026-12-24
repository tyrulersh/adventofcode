package com.tylerlogic.adventofcode.year2026.solutions.day5.commands;

import lombok.RequiredArgsConstructor;

import static java.lang.Integer.parseInt;
import static java.util.regex.Pattern.compile;

@RequiredArgsConstructor
public class Multiply implements Command {
    private final int multiplier;

    @Override
    public int apply(int n) {
        return n*multiplier;
    }

    public static ParserChainComponent parser() {
        return new ParserChainComponent(
                compile("^\\[\\*(?<multiplier>\\d)]$"),
                matcher -> new Multiply(parseInt(matcher.group("multiplier"))));
    }

    @Override
    public String toString() {
        return "[*" + multiplier + "]";
    }
}
