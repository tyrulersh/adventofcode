package com.tylerlogic.adventofcode.year2026;

import dagger.Component;

import javax.inject.Singleton;
import java.util.Map;

@Singleton
@Component(modules = DependencyModule.class)
public interface Application {
    Map<String, Solver> solvers();
}
