package com.tylerlogic.adventofcode.year2026.solutions.day6;

import lombok.EqualsAndHashCode;
import lombok.Value;
import lombok.experimental.Accessors;

import java.util.HashSet;
import java.util.Set;

@Value
@Accessors(fluent = true)
@EqualsAndHashCode(exclude = "neighbors")
public class Node {
    int value;
    Set<Node> neighbors = new HashSet<>();

    public void addNeighbor(Node that) {
        this.neighbors.add(that);
        that.neighbors.add(this);
    }
}
