package com.tylerlogic.adventofcode.year2026;

import java.util.Scanner;

/**
  * Hello world!
  */
public class App {
    private static final Application di = DaggerApplication.create();
    public static void main(String[] args) {
        String name = args[0];
        di.solvers().get(name).solve(new Scanner(System.in), System.out);
    }
}
