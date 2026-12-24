package com.tylerlogic.adventofcode.year2026.solutions.day5.commands;

import lombok.RequiredArgsConstructor;

import static java.lang.Integer.parseInt;
import static java.util.regex.Pattern.compile;

@RequiredArgsConstructor
public class Append implements Command {
    private final int appendix;

    @Override
    public int apply(int n) {
        return 10*n + appendix;
    }

    public static ParserChainComponent parser() {
        return new ParserChainComponent(
                compile("^\\[(?<appendix>\\d)]$"),
                matcher -> new Append(parseInt(matcher.group("appendix"))));
    }

    @Override
    public String toString() {
        return "[" + appendix + "]";
    }
}
