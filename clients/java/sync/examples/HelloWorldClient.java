/**
 * Hello World Client example for unsandbox Java SDK - Synchronous Version
 *
 * Executes a tiny Python program through our real API using Un's public
 * library API and verifies its output. Exits 1 on any error.
 *
 * Credentials resolve via our SDK's 4-tier lookup: UNSANDBOX_PUBLIC_KEY /
 * UNSANDBOX_SECRET_KEY env vars, then ~/.unsandbox/accounts.csv, then ./accounts.csv.
 *
 * To compile:
 *     javac -cp ../src HelloWorldClient.java
 *
 * To run:
 *     export UNSANDBOX_PUBLIC_KEY="your-public-key"
 *     export UNSANDBOX_SECRET_KEY="your-secret-key"
 *     java -cp .:../src HelloWorldClient
 *
 * Expected output:
 *     Executing code synchronously...
 *     Result status: completed
 *     Output: Hello from unsandbox!
 */

import java.util.Map;

public class HelloWorldClient {

    private static final String EXPECTED = "Hello from unsandbox!";

    public static void main(String[] args) {
        String code = "print(\"" + EXPECTED + "\")";

        try {
            System.out.println("Executing code synchronously...");
            // null keys: our SDK resolves credentials (env, then accounts.csv)
            Map<String, Object> result = Un.executeCode("python", code, null, null);

            // Sync /execute returns exit_code (status may be absent).
            // A non-zero exit_code is a failure even when status says "completed".
            Object statusObj = result.get("status");
            String status = statusObj != null ? statusObj.toString() : null;
            Object exitCode = result.get("exit_code");
            boolean ok = exitCode != null
                ? (exitCode instanceof Number && ((Number) exitCode).intValue() == 0
                    && (status == null || "completed".equals(status)))
                : "completed".equals(status);

            Object stdoutObj = result.get("stdout");
            String stdout = stdoutObj != null ? stdoutObj.toString() : "";
            Object stderrObj = result.get("stderr");
            String stderr = stderrObj != null ? stderrObj.toString() : "";

            if (!ok) {
                System.err.println("Execution failed with status: " + status + ", exit_code: " + exitCode);
                if (!stderr.isEmpty()) {
                    System.err.println("Stderr: " + stderr);
                }
                Object err = result.get("error");
                if (err != null) {
                    System.err.println("Error: " + err);
                }
                System.exit(1);
            }

            System.out.println("Result status: " + (status != null ? status : "completed"));
            System.out.println("Output: " + stdout.trim());

            // Never claim success unless our expected output actually came back
            if (!stdout.contains(EXPECTED)) {
                System.err.println("Error: expected output '" + EXPECTED + "' not found");
                if (!stderr.isEmpty()) {
                    System.err.println("Stderr: " + stderr);
                }
                System.exit(1);
            }
        } catch (Un.CredentialsException e) {
            System.err.println("Credentials error: " + e.getMessage());
            System.exit(1);
        } catch (Un.ApiException e) {
            // 402/403 credit and 429 limits carry our API message, top-up URL, retry hint
            System.err.println(e.formatHint());
            System.exit(1);
        } catch (Exception e) {
            System.err.println("Error: " + e.getMessage());
            System.exit(1);
        }
    }
}
