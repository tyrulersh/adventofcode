package com.tylerlogic.adventofcode.year2026;

import com.tylerlogic.adventofcode.year2026.solutions.DayFour;
import com.tylerlogic.adventofcode.year2026.solutions.DayOne;
import com.tylerlogic.adventofcode.year2026.solutions.DayTwo;
import com.tylerlogic.adventofcode.year2026.solutions.day3.DayThree;
import com.tylerlogic.adventofcode.year2026.solutions.day5.DayFive;
import com.tylerlogic.adventofcode.year2026.solutions.day5.commands.*;
import dagger.Module;
import dagger.Provides;
import dagger.multibindings.IntoMap;
import dagger.multibindings.StringKey;

import java.util.Comparator;
import java.util.Optional;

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
    @IntoMap
    @StringKey("day5.part1")
    static Solver dayFivePartOne() {
        ParserChainComponent parserChain = Append.parser();
        parserChain
                .then(Backspace.parser())
                .then(Divide.parser())
                .then(Multiply.parser())
                .then(Octal.parser())
                .then(ReplaceDigit.parser());
        return new DayFive(parserChain, 3);
    }
}
