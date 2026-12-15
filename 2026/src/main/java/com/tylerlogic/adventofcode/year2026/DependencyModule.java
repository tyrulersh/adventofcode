package com.tylerlogic.adventofcode.year2026;

import com.tylerlogic.adventofcode.year2026.solutions.DayOne;
import dagger.Binds;
import dagger.Module;
import dagger.multibindings.IntoMap;
import dagger.multibindings.StringKey;

@Module
public interface DependencyModule {
    @Binds
    @IntoMap
    @StringKey("day1")
    Solver bind(DayOne impl);
}
