package com.tylerlogic.adventofcode.year2026.solutions.day5.commands;

import static java.util.regex.Pattern.compile;

public class Backspace implements Command {
    @Override
    public int apply(int n) {
        return n / 10;
    }

    public static ParserChainComponent parser() {
        return new ParserChainComponent(
                compile("^\\[bksp]$"),
                matcher -> new Backspace());
    }

    @Override
    public String toString() {
        return "[bksp]";
    }
}