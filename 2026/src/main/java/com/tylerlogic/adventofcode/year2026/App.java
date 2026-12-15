package com.tylerlogic.adventofcode.year2026;

import java.util.Scanner;

/**
  * Hello world!
  */
public class App {
    private static final Application di = DaggerApplication.create();
    public static void main(String[] args) {
        String day = args[0] + "." + args[1];
        di.solvers().get(day).solve(new Scanner(System.in), System.out);
    }
}
