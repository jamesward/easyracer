/*
 * Copyright (c) 2026, Antonio Gabriel Muñoz Conejo <me AT tonivade DOT es>
 * Distributed under the terms of the MIT License
 */
package es.tonivade.racer;

import com.github.tonivade.diesel.Program;
import com.github.tonivade.diesel.Result;

import java.net.URI;

/**
 * With a scenario number and a base url, runs that scenario and prints its result.
 * With no arguments, runs all the scenarios against http://localhost:8080.
 */
public final class Main {

  private Main() {}

  public static void main(String[] args) {
    if (args.length == 2) {
      var scenarios = new Scenarios(URI.create(args[1]));
      var result = run(scenario(scenarios, Integer.parseInt(args[0])));
      // exit even if leftover threads or connections remain
      System.exit(result instanceof Result.Success ? 0 : 1);
    } else if (args.length == 0) {
      var scenarios = new Scenarios(URI.create("http://localhost:8080"));
      for (int i = 1; i <= 15; i++) {
        run(scenario(scenarios, i));
      }
      System.exit(0);
    } else {
      System.err.println("usage: java-diesel [<scenario 1-15> <base url>]");
      System.exit(2);
    }
  }

  private static Program<Http, ?, String> scenario(Scenarios scenarios, int number) {
    return switch (number) {
      case 1 -> scenarios.scenario1();
      case 2 -> scenarios.scenario2();
      case 3 -> scenarios.scenario3();
      case 4 -> scenarios.scenario4();
      case 5 -> scenarios.scenario5();
      case 6 -> scenarios.scenario6();
      case 7 -> scenarios.scenario7();
      case 8 -> scenarios.scenario8();
      case 9 -> scenarios.scenario9();
      case 10 -> scenarios.scenario10();
      case 11 -> scenarios.scenario11();
      case 12 -> scenarios.scenario12();
      case 13 -> scenarios.scenario13();
      case 14 -> scenarios.scenario14();
      case 15 -> scenarios.scenario15();
      default -> throw new IllegalArgumentException("unknown scenario: " + number);
    };
  }

  private static Result<?, String> run(Program<Http, ?, String> program) {
    var result = program.eval(new HttpImpl());
    switch (result) {
      case Result.Success<?, String>(var value) -> System.out.println(value);
      case Result.Failure<?, String>(var error) -> System.err.println("failed: " + error);
    }
    return result;
  }
}
