package com.tylerlogic.adventofcode.year2026;

import com.google.common.io.Resources;
import com.google.common.reflect.ClassPath;
import lombok.Builder;
import lombok.Value;
import lombok.With;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

import java.io.*;
import java.time.Duration;
import java.util.function.Supplier;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import static com.google.common.io.Resources.getResource;
import static java.nio.charset.Charset.defaultCharset;
import static org.assertj.core.api.Assertions.assertThat;

public class AppTest {
    @Value
    @With
    @Builder
    private static class TestCase {
        private final String day;
        private final String part;
        private final String useCase;
        @Builder.Default
        private final String input = null;
        @Builder.Default
        private final String expectedOutput = null;
        /**
         * Indicates if the test case should execute or not, e.g. if the right environment exists.
         */
        @Builder.Default
        Supplier<Boolean> executionProbe = () -> true;

        public InputStream input() {
            if (input != null) {
                return new ByteArrayInputStream(input.getBytes(defaultCharset()));
            }
            String name = "io_test_cases/" + day + "/" + part + "-" + useCase + ".in.txt";
            try {
                return getResource(name).openStream();
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        }

        public String expectedOutput() {
            if (expectedOutput != null) {
                return expectedOutput;
            }
            String name = "io_test_cases/" + day + "/" + part + "-" + useCase + ".expected.txt";
            try {
                return Resources.toString(getResource(name), defaultCharset());
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        }
    }

    private final InputStream originalIn = System.in;
    private final PrintStream originalOut = System.out;

    @AfterEach
    public void restoreSystemIn() {
        System.setIn(originalIn);
        System.setOut(originalOut);
    }

    @ParameterizedTest
    @MethodSource("getAllTestCases")
    public void allTestCases(TestCase testcase) {
        if (!testcase.getExecutionProbe().get()) {
            System.err.println("WARNING: Execution probe failed for case, skipping " + testcase);
            return;
        }
        System.setIn(testcase.input());

        ByteArrayOutputStream out = new ByteArrayOutputStream();
        System.setOut(new PrintStream(out));

        App.main(new String[] {testcase.getDay(), testcase.getPart()});
        assertThat(out.toString()).isEqualTo(testcase.expectedOutput());
    }

    private static final Pattern TEST_CASE_PATTERN = Pattern.compile("^io_test_cases/(?<day>day\\d+)/(?<part>part\\d+)-(?<useCase>[^/]+).in.txt$");

    static Stream<TestCase> getAllTestCases() throws IOException {
        ClassPath classPath = ClassPath.from(Thread.currentThread().getContextClassLoader());
        Stream<TestCase> classpath = classPath.getResources().stream()
                .map(ClassPath.ResourceInfo::getResourceName)
                .map(TEST_CASE_PATTERN::matcher)
                .filter(Matcher::matches)
                .map(matcher -> TestCase.builder()
                        .day(matcher.group("day"))
                        .part(matcher.group("part"))
                        .useCase(matcher.group("useCase"))
                        .build())
                .map(testcase ->
                    testcase.getDay().equalsIgnoreCase("day7") && testcase.getPart().equalsIgnoreCase("part1")
                            ? testcase.withExecutionProbe(new HasSwiProlog())
                            : testcase);
        TestCase day4Part1 = TestCase.builder().day("day4").part("part1").build();
        int day4part1I = 1;
        TestCase day5Part1 = TestCase.builder().day("day5").part("part1").build();
        int day5part1I = 1;
        TestCase day5Part2 = TestCase.builder().day("day5").part("part2").build();
        int day5part2I = 1;
        Stream<TestCase> manual = Stream.of(
                day4Part1.withUseCase("example" + String.format("%02d", day4part1I))
                        .withInput("rgbrgbrgbr")
                        .withExpectedOutput("3"),
                day4Part1.withUseCase("example" + String.format("%02d", day4part1I))
                        .withInput("?rv")
                        .withExpectedOutput("2"),
                day4Part1.withUseCase("example" + String.format("%02d", day4part1I))
                        .withInput("o??v???y")
                        .withExpectedOutput("5"),
                day4Part1.withUseCase("example" + String.format("%02d", day4part1I))
                        .withInput("??bg?v??")
                        .withExpectedOutput("4"),
                day4Part1.withUseCase("example" + String.format("%02d", day4part1I))
                        .withInput("??b?????")
                        .withExpectedOutput("1"),
                day4Part1.withUseCase("example" + String.format("%02d", day4part1I))
                        .withInput("???")
                        .withExpectedOutput("1"),
                day4Part1.withUseCase("example" + String.format("%02d", day4part1I))
                        .withInput("roygbv")
                        .withExpectedOutput("6"),
                day5Part1.withUseCase("example" + String.format("%02d", day5part1I))
                        .withInput("[9] [*9] [/2] [1->9] [oct] [bksp]")
                        .withExpectedOutput("4268"),
                day5Part2.withUseCase("example" + String.format("%02d", day5part2I))
                        .withInput("[9] [*9] [/2] [1->9] [oct] [bksp]")
                        .withExpectedOutput("35332647"),
                TestCase.builder()
                        .day("day7")
                        .part("part1")
                        .useCase("example1")
                        .input("A is at 10606,13707\n" +
                                "B is +17,-161 from A\n" +
                                "C is -91,+60 from D\n" +
                                "E is at 10379,13888\n" +
                                "G is +0,-0 from H\n" +
                                "SHOVEL is between F and C\n" +
                                "F is at 9960,13817\n" +
                                "D is between E and B")
                        .expectedOutput("10185,13797")
                        .executionProbe(new HasSwiProlog())
                        .build()
        );
        return Stream.concat(classpath, manual);
    }

    private static class HasSwiProlog implements Supplier<Boolean> {
        @Override
        public Boolean get() {
            String program = "swipl";
            ProcessBuilder processBuilder = new ProcessBuilder().command(program, "--help");
            Process process;
            try {
                process = processBuilder.start();
            } catch (IOException e) {
                if (e.getMessage().contains(program) && e.getMessage().contains("No such file or directory")) {
                    System.err.println("WARNING: program not found '" + program + "'");
                    return false;
                }
                throw new RuntimeException(e);
            }
            try {
                process.waitFor(Duration.ofSeconds(10));
            } catch (InterruptedException e) {
                throw new RuntimeException(e);
            }
            int exitValue = process.exitValue();
            return exitValue == 0;
        }
    }
}
