package com.tylerlogic.adventofcode.year2026.solutions.day5.commands;

import lombok.NonNull;
import lombok.RequiredArgsConstructor;

import java.util.Optional;
import java.util.function.Function;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

@RequiredArgsConstructor
public class ParserChainComponent {
    private final Pattern pattern;
    private final Function<Matcher, Command> commandConstructor;
    private ParserChainComponent next;

    public ParserChainComponent then(@NonNull ParserChainComponent next) {
        this.next = next;
        return next;
    }

    public Optional<Command> parse(String command) {
        Matcher matcher = pattern.matcher(command);
        if (matcher.matches()) {
            return Optional.of(commandConstructor.apply(matcher));
        }
        return Optional.ofNullable(next).flatMap(chain -> chain.parse(command));
    }
}
