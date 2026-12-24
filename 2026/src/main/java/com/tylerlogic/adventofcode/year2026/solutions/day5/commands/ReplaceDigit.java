package com.tylerlogic.adventofcode.year2026.solutions.day5.commands;

import lombok.RequiredArgsConstructor;

import static java.lang.Integer.parseInt;
import static java.util.regex.Pattern.compile;

@RequiredArgsConstructor
public class ReplaceDigit implements Command {
    private final int from;
    private final int to;

    @Override
    public int apply(int n) {
        if (n == 0 && from == 0) {
            return to;
        }
        assert from < 10 : "digit expected for 'from', instead got " + from;
        assert to < 10 : "digit expected for 'to', instead got " + to;
        int replacement = 0;
        int digitCoord = 1;
        while (n/digitCoord > 0) {
            int digit = (n/digitCoord) % 10;
            replacement += (digit == from ? to : digit)*digitCoord;
            digitCoord *= 10;
        }
        return replacement;
    }

    public static ParserChainComponent parser() {
        return new ParserChainComponent(
                compile("^\\[(?<from>\\d)->(?<to>\\d)]$"),
                matcher -> new ReplaceDigit(parseInt(matcher.group("from")), parseInt(matcher.group("to"))));
    }

    @Override
    public String toString() {
        return "[" + from + "->" + to + "]";
    }
}
