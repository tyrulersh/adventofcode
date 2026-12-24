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
                        .build());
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
                        .withExpectedOutput("35332647")
        );
        return Stream.concat(classpath, manual);
    }
}
