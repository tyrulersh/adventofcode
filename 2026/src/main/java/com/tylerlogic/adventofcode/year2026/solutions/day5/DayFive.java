package com.tylerlogic.adventofcode.year2026.solutions.day5;

import com.tylerlogic.adventofcode.year2026.Solver;
import com.tylerlogic.adventofcode.year2026.solutions.day5.commands.Command;
import com.tylerlogic.adventofcode.year2026.solutions.day5.commands.ParserChainComponent;
import lombok.*;
import lombok.experimental.Accessors;

import java.io.PrintStream;
import java.util.*;
import java.util.function.Predicate;
import java.util.stream.Stream;

import static java.util.stream.Collectors.*;

@RequiredArgsConstructor
public class DayFive implements Solver {
    private final ParserChainComponent parser;
    private final Predicate<Node> reachLimitCriteria;

    @Override
    public void solve(Scanner in, PrintStream out) {
        Set<Command> commands = parseCommands(in);
        Set<Node> reachable = reachableNodes(Node.builder().layer(0).value(0).build(), commands);
        //reachable.stream()
        //        .map(Node::toString)
        //        .forEach(System.err::println);
        Set<Integer> uniqueValues = reachable.stream()
                .map(Node::value)
                .collect(toSet());
        out.print(uniqueValues.stream().mapToInt(i -> i).sum());
    }

    private Set<Command> parseCommands(Scanner in) {
        return in.tokens()
                .map(parser::parse)
                .map(Optional::orElseThrow)
                .collect(toSet());
    }

    private Set<Node> reachableNodes(Node root, Set<Command> commands) {
        Set<Node> visited = new HashSet<>();
        Queue<Node> queue = Stream.of(root).collect(toCollection(LinkedList::new));
        while (!queue.isEmpty()) {
            Node node = queue.remove();
            if (!visited.contains(node) && reachLimitCriteria.negate().test(node)) {
                visited.add(node);
                queue.addAll(getChildren(node, commands));
            }
        }
        return visited;
    }

    private Set<Node> getChildren(Node node, Set<Command> commands) {
        return commands.stream()
                .map(command -> Node.builder()
                        .layer(node.layer() + 1)
                        .value(command.apply(node.value()))
                        .pressedButtons(node.pressedButtons())
                        .pressedButton(command)
                        .build())
                .collect(toSet());
    }

    @Value
    @Builder
    @EqualsAndHashCode(exclude = "pressedButtons")
    @Accessors(fluent = true)
    public static class Node {
        int layer;
        int value;
        @Singular
        List<Command> pressedButtons;

        public String toString() {
            return value + ": " + pressedButtons.stream().map(Command::toString).collect(joining());
        }
    }
}