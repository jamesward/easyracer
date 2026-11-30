package info.jab.easyracer;

import java.net.URI;
import java.util.stream.IntStream;

import org.jspecify.annotations.NullMarked;

// With no arguments, runs all scenarios against http://localhost:8080
// With a scenario number and a base URL, runs that scenario and prints its result
@NullMarked
public final class Main {

    private Main() { }

    public static void main(String[] args) {
        int status = 0;
        try {
            if (args.length == 2) {
                var scenarios = new Scenarios(URI.create(args[1]));
                System.out.println(scenarios.scenario(Integer.parseInt(args[0])));
            } else if (args.length == 0) {
                var scenarios = new Scenarios(URI.create("http://localhost:8080"));
                IntStream.rangeClosed(1, 15).forEach(n -> System.out.println(scenarios.scenario(n)));
            } else {
                System.err.println("usage: run.sh [<scenario 1-15> <base url>]");
                status = 2;
            }
        } catch (RuntimeException e) {
            e.printStackTrace();
            status = 1;
        }
        // exit even if leftover requests or tasks remain
        System.out.flush();
        System.exit(status);
    }
}
