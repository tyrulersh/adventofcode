package com.tylerlogic.adventofcode.year2026;

import com.tylerlogic.adventofcode.year2026.solutions.DayFour;
import com.tylerlogic.adventofcode.year2026.solutions.DayOne;
import com.tylerlogic.adventofcode.year2026.solutions.DayTwo;
import com.tylerlogic.adventofcode.year2026.solutions.day3.DayThree;
import com.tylerlogic.adventofcode.year2026.solutions.day5.DayFive;
import com.tylerlogic.adventofcode.year2026.solutions.day5.commands.*;
import com.tylerlogic.adventofcode.year2026.solutions.day6.DaySix;
import com.tylerlogic.adventofcode.year2026.solutions.day7.DaySeven;
import com.tylerlogic.adventofcode.year2026.solutions.day7.transformation.PatternStrategy;
import com.tylerlogic.adventofcode.year2026.solutions.day7.transformation.PatternTransformer;
import com.tylerlogic.adventofcode.year2026.solutions.day7.transformation.PrologPredicateTransformer;
import dagger.Binds;
import dagger.Module;
import dagger.Provides;
import dagger.multibindings.IntoMap;
import dagger.multibindings.StringKey;

import java.util.*;
import java.util.function.Predicate;
import java.util.regex.Pattern;

@Module
public interface DependencyModule {
    @Provides
    @IntoMap
    @StringKey("day1.part1")
    static Solver dayOnePartOne() {
        return new DayOne(true);
    }

    @Provides
    @IntoMap
    @StringKey("day1.part2")
    static Solver dayOnePartTwo() {
        return new DayOne(false);
    }

    @Provides
    @IntoMap
    @StringKey("day2.part1")
    static Solver dayTwoPartOne() {
        return new DayTwo("roygbv", Optional.empty());
    }

    @Provides
    @IntoMap
    @StringKey("day2.part2")
    static Solver dayTwoPartTwo() {
        Comparator<Character> sorter = Comparator.comparingInt(c -> switch (c) {
            case 'r' -> 0;
            case 'o' -> 5;
            case 'y' -> 4;
            case 'g' -> 3;
            case 'b' -> 2;
            case 'v' -> 1;
            default -> throw new IllegalStateException("Character not in program language: " + c);
        });
        return new DayTwo("roygbv", Optional.of(sorter));
    }

    @Provides
    @IntoMap
    @StringKey("day3.part1")
    static Solver dayThreePartOne() {
        return new DayThree(false);
    }

    @Provides
    @IntoMap
    @StringKey("day3.part2")
    static Solver dayThreePartTwo() {
        return new DayThree(true);
    }

    @Provides
    @IntoMap
    @StringKey("day4.part1")
    static Solver dayFourPartOne() {
        return new DayFour(false);
    }

    @Provides
    @IntoMap
    @StringKey("day4.part2")
    static Solver dayFourPartTwo() {
        return new DayFour(true);
    }

    @Provides
    static ParserChainComponent parserChain() {
        ParserChainComponent parserChain = Append.parser();
        parserChain
                .then(Backspace.parser())
                .then(Divide.parser())
                .then(Multiply.parser())
                .then(Octal.parser())
                .then(ReplaceDigit.parser());
        return parserChain;
    }

    @Provides
    @IntoMap
    @StringKey("day5.part1")
    static Solver dayFivePartOne(ParserChainComponent parserChain) {
        return new DayFive(parserChain, node -> node.layer() > 3);
    }

    @Provides
    @IntoMap
    @StringKey("day5.part2")
    static Solver dayFivePartTwo(ParserChainComponent parserChain) {
        // Need to check seen values here to avoid *9, /9, *9, /9 types of sequences.
        Set<Integer> seenValues = new HashSet<>();
        Predicate<DayFive.Node> reachLimit = node -> {
            boolean seenValue = seenValues.contains(node.value());
            seenValues.add(node.value());
            return seenValue || node.value() >= 10_000;
        };
        return new DayFive(parserChain, reachLimit);
    }

    @Binds
    @IntoMap
    @StringKey("day6.part1")
    Solver daySixPartOne(DaySix daySix);

    @Binds
    @IntoMap
    @StringKey("day6.part2")
    Solver daySixPartTwo(DaySix daySix);

    @Provides
    static Map<Pattern, PrologPredicateTransformer> patternTransformerMap() {
        Pattern fixedLocationPattern = Pattern.compile("(?<point>[A-Z]+) is at (?<x>\\d+),(?<y>\\d+)");
        Pattern translationPattern = Pattern.compile("(?<target>[A-Z]+) is (?<x>[-+]\\d+),(?<y>[-+]\\d+) from (?<source>[A-Z]+)");
        Pattern betweenPattern = Pattern.compile("(?<midpoint>[A-Z]+) is between (?<p>[A-Z]+) and (?<q>[A-Z]+)");
        return Map.of(
                fixedLocationPattern, PatternTransformer.builder()
                        .pattern(fixedLocationPattern)
                        .template("fixed_location(${point}, ${x}, ${y}).")
                        .groupValueTransformer("point", String::toLowerCase)
                        .build(),
                translationPattern, PatternTransformer.builder()
                        .pattern(translationPattern)
                        .template("translation(${target}, ${x}, ${y}, ${source}).")
                        .groupValueTransformer("source", String::toLowerCase)
                        .groupValueTransformer("target", String::toLowerCase)
                        .build(),
                betweenPattern, PatternTransformer.builder()
                        .pattern(betweenPattern)
                        .template("between(${midpoint}, ${p}, ${q}).")
                        .groupValueTransformer("midpoint", String::toLowerCase)
                        .groupValueTransformer("p", String::toLowerCase)
                        .groupValueTransformer("q", String::toLowerCase)
                        .build()
        );
    }

    @Binds
    PrologPredicateTransformer predicateTransformer(PatternStrategy impl);

    @Binds
    @IntoMap
    @StringKey("day7.part1")
    Solver daySevenPartOne(DaySeven day);
}
