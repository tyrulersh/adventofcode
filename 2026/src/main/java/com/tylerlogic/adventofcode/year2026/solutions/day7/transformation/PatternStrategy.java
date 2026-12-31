package com.tylerlogic.adventofcode.year2026.solutions.day7.transformation;

import lombok.RequiredArgsConstructor;

import javax.inject.Inject;
import javax.inject.Singleton;
import java.util.Map;
import java.util.Optional;
import java.util.regex.Pattern;

@Singleton
@RequiredArgsConstructor(onConstructor = @__(@Inject))
public class PatternStrategy implements PrologPredicateTransformer {
    private final Map<Pattern, PrologPredicateTransformer> transformers;

    @Override
    public String transform(String input) {
        Optional<PrologPredicateTransformer> transformer = transformers.keySet().stream()
                .filter(pattern -> pattern.matcher(input).matches())
                .map(transformers::get)
                .findFirst();
        return transformer.orElseThrow().transform(input);
    }
}
