package com.tylerlogic.adventofcode.year2026.solutions.day5.commands;

import static java.util.regex.Pattern.compile;

public class Octal implements Command {
    @Override
    public int apply(int n) {
        return Integer.parseInt(Integer.toOctalString(n));
    }

    public static ParserChainComponent parser() {
        return new ParserChainComponent(
                compile("^\\[oct]$"),
                matcher -> new Octal());
    }

    @Override
    public String toString() {
        return "[oct]";
    }
}
