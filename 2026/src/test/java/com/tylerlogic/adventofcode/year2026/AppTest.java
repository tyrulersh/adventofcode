package com.tylerlogic.adventofcode.year2026;

import com.google.common.io.Resources;
import com.google.common.reflect.ClassPath;
import lombok.Builder;
import lombok.Value;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.PrintStream;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import static com.google.common.io.Resources.getResource;
import static java.nio.charset.Charset.defaultCharset;
import static org.assertj.core.api.Assertions.assertThat;

public class AppTest {
    @Value
    @Builder
    private static class TestCase {
        private final String day;
        private final String part;
        private final String useCase;

        public String inputName() {
            return "io_test_cases/" + day + "/" + part + "-" + useCase + ".in.txt";
        }

        public String expectedName() {
            return "io_test_cases/" + day + "/" + part + "-" + useCase + ".expected.txt";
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
    public void allTestCases(TestCase testcase) throws IOException {
        InputStream in = getResource(testcase.inputName()).openStream();
        System.setIn(in);

        ByteArrayOutputStream out = new ByteArrayOutputStream();
        System.setOut(new PrintStream(out));

        App.main(new String[] {testcase.getDay(), testcase.getPart()});
        String expectedOutput = Resources.toString(getResource(testcase.expectedName()), defaultCharset());
        assertThat(out.toString()).isEqualTo(expectedOutput);
    }

    private static final Pattern TEST_CASE_PATTERN = Pattern.compile("^io_test_cases/(?<day>day\\d+)/(?<part>part\\d+)-(?<useCase>[^/]+).in.txt$");

    static Stream<TestCase> getAllTestCases() throws IOException {
        ClassPath classPath = ClassPath.from(Thread.currentThread().getContextClassLoader());
        return classPath.getResources().stream()
                .map(ClassPath.ResourceInfo::getResourceName)
                .map(TEST_CASE_PATTERN::matcher)
                .filter(Matcher::matches)
                .map(matcher -> TestCase.builder()
                        .day(matcher.group("day"))
                        .part(matcher.group("part"))
                        .useCase(matcher.group("useCase"))
                        .build());
    }
}
