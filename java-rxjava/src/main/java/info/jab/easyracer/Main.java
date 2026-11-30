package info.jab.easyracer;

import module java.base;

import org.jspecify.annotations.NullMarked;

import io.reactivex.rxjava4.core.Single;

/**
 * With a scenario number and a base URL (e.g. {@code 4 http://localhost:8080}), runs that scenario and prints its result.
 * With no arguments, runs all scenarios against {@code http://localhost:8080}.
 */
@NullMarked
public final class Main {

    private Main() {}

    private static Single<String> scenario(Scenarios scenarios, int number) {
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
            default -> throw new IllegalArgumentException("Unknown scenario: " + number);
        };
    }

    public static void main(String[] args) {
        int status = 0;
        try {
            if (args.length == 2) {
                var scenarios = new Scenarios(new URI(args[1]));
                System.out.println(scenario(scenarios, Integer.parseInt(args[0])).blockingGet());
            } else if (args.length == 0) {
                var scenarios = new Scenarios(new URI("http://localhost:8080"));
                for (int number = 1; number <= 15; number++) {
                    System.out.println(scenario(scenarios, number).blockingGet());
                }
            } else {
                System.err.println("usage: java-rxjava [<scenario 1-15> <base url>]");
                status = 2;
            }
        } catch (Exception e) {
            e.printStackTrace();
            status = 1;
        }
        System.out.flush();
        // exit even if losers' requests or tasks are still running
        System.exit(status);
    }
}
