package com.tylerlogic.adventofcode.year2026;

import com.tylerlogic.adventofcode.year2026.solutions.DayOne;
import com.tylerlogic.adventofcode.year2026.solutions.DayTwo;
import dagger.Binds;
import dagger.Module;
import dagger.Provides;
import dagger.multibindings.IntoMap;
import dagger.multibindings.StringKey;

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
        return new DayTwo("roygbv");
    }
}
