package com.tylerlogic.adventofcode.year2026.solutions.day7;

import com.google.common.io.Resources;
import com.tylerlogic.adventofcode.year2026.Solver;
import com.tylerlogic.adventofcode.year2026.solutions.day7.transformation.PrologPredicateTransformer;
import lombok.RequiredArgsConstructor;

import javax.inject.Inject;
import java.io.BufferedWriter;
import java.io.IOException;
import java.io.PrintStream;
import java.time.Duration;
import java.util.Scanner;
import java.util.stream.Stream;

import static com.google.common.io.Resources.getResource;
import static com.google.common.io.Resources.readLines;
import static java.lang.System.lineSeparator;
import static java.nio.charset.StandardCharsets.UTF_8;
import static java.util.stream.Collectors.joining;

@RequiredArgsConstructor(onConstructor = @__(@Inject))
public class DaySeven implements Solver {
    private final PrologPredicateTransformer transformer;

    @Override
    public void solve(Scanner in, PrintStream out) {
        Stream<String> predicates = in.useDelimiter("\\R").tokens()
                .map(transformer::transform);
        String program = createPrologSource(predicates);
        String output = executeProgram(program);
        out.print(parsePrologOutput(output));
    }

    private String createPrologSource(Stream<String> predicates) {
        try {
            Stream<String> rules = readLines(getResource(DaySeven.class, "part1-rules.pl"), UTF_8).stream();
            // Predicates need to be sorted for non-finicky prolog execution.
            return Stream.concat(predicates.sorted(), rules)
                    .collect(joining(lineSeparator()));
        } catch (IOException e) {
            throw new RuntimeException(e);
        }
    }

    // source in, stdout out
    // swipl -q -s /dev/stdin -g "once(location(shovel, X, Y)), format('X = ~w, Y = ~w~n', [X, Y])" -t halt
    private String executeProgram(String program) {
        try {
            Process process = new ProcessBuilder(
                    "swipl",
                    "-q",
                    "-s", "/dev/stdin",
                    "-g", "once(location(shovel, X, Y)), format('X = ~w, Y = ~w~n', [X, Y])",
                    "-t", "halt")
                    .start();

            // 1. Write string to process stdin and close to send EOF
            try (BufferedWriter writer = process.outputWriter(UTF_8)) {
                writer.write(program);
            }

            String output = new String(process.getInputStream().readAllBytes(), UTF_8);
            String error = new String(process.getErrorStream().readAllBytes(), UTF_8);
            process.waitFor(Duration.ofSeconds(10));
            assert error.isEmpty() : "Expecting no STDERR content, but got: " + error;
            return output;
        } catch (IOException | InterruptedException e) {
            throw new RuntimeException(e);
        }
    }

    // example output
    // X = 10185, Y = 13797
    private String parsePrologOutput(String output) {
        return output
                .transform(String::trim)
                .replaceAll("[XY =]", "");
    }
}
