package com.tylerlogic.adventofcode.year2026.solutions.day7.transformation;

import lombok.Builder;
import lombok.RequiredArgsConstructor;
import lombok.Singular;
import org.apache.commons.text.StringSubstitutor;

import javax.inject.Inject;
import java.util.Map;
import java.util.function.Function;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static java.util.function.Function.identity;
import static java.util.stream.Collectors.toMap;

@Builder
@RequiredArgsConstructor(onConstructor = @__(@Inject))
public class PatternTransformer implements PrologPredicateTransformer {
    private final Pattern pattern;
    private final String template;
    @Singular
    private final Map<String, Function<String, String>> groupValueTransformers;

    @Override
    public String transform(String input) {
        Matcher matcher = pattern.matcher(input);
        assert matcher.matches();
        Map<String, String> args = matcher.namedGroups().keySet().stream()
                .collect(toMap(
                        identity(),
                        group -> transformValue(group, matcher.group(group))));
        return StringSubstitutor.replace(template, args);
    }

    private String transformValue(String groupName, String value) {
        return groupValueTransformers.getOrDefault(groupName, identity()).apply(value);
    }
}
