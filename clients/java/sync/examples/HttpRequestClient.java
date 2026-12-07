/**
 * HTTP Request Client example for unsandbox Java SDK - Synchronous Version
 *
 * Our sync SDK speaks HTTP through HttpURLConnection. This example makes real
 * requests to our unsandbox API (mirrors clients/python/sync/examples/http_request.py):
 *   1. Un.healthCheck()   - unauthenticated GET /health
 *   2. Un.getLanguages()  - HMAC-signed GET /languages
 *   3. Un.executeCode()   - HMAC-signed POST /execute, parsing a JSON body in a sandbox
 *
 * Our sandboxed code needs no outbound network (default zerotrust mode works).
 * Exits 1 on credential, API, or verification errors - never silently passes.
 *
 * To compile:
 *     javac -cp ../src HttpRequestClient.java
 *
 * To run:
 *     export UNSANDBOX_PUBLIC_KEY="your-public-key"
 *     export UNSANDBOX_SECRET_KEY="your-secret-key"
 *     java -cp .:../src HttpRequestClient
 *
 * Expected output:
 *     Executing HTTP requests against our API...
 *     GET /health: OK
 *     GET /languages: N languages
 *
 *     === STDOUT ===
 *     Status Code: 200
 *     Origin: 1.2.3.4
 */

import java.util.List;
import java.util.Map;

public class HttpRequestClient {

    private static final String PARSE_CODE = String.join("\n",
        "import json",
        "response = '{\"origin\": \"1.2.3.4\", \"status\": 200}'",
        "data = json.loads(response)",
        "print(f\"Status Code: {data['status']}\")",
        "print(f\"Origin: {data['origin']}\")",
        "");

    public static void main(String[] args) {
        System.exit(run());
    }

    private static int run() {
        System.out.println("Executing HTTP requests against our API...");
        if (!Un.healthCheck()) {
            System.err.println("Error: GET /health failed");
            return 1;
        }
        System.out.println("GET /health: OK");

        Map<String, Object> result;
        try {
            // null keys -> SDK credential resolution (env > ~/.unsandbox/accounts.csv > ./accounts.csv)
            List<String> languages = Un.getLanguages(null, null);
            System.out.println("GET /languages: " + languages.size() + " languages");
            if (!languages.contains("python")) {
                System.err.println("Error: python missing from /languages");
                return 1;
            }
            result = Un.executeCode("python", PARSE_CODE, null, null);
        } catch (Un.CredentialsException e) {
            System.err.println("Error: missing credentials: " + e.getMessage());
            return 1;
        } catch (Exception e) {
            System.err.println("Error: " + e.getMessage());
            e.printStackTrace();
            return 1;
        }

        Object stdoutObj = result.get("stdout");
        String stdout = stdoutObj == null ? "" : stdoutObj.toString().trim();
        System.out.println("\n=== STDOUT ===");
        System.out.println(stdout);

        Object exitCode = result.get("exit_code");
        boolean ok = exitCode instanceof Number && ((Number) exitCode).intValue() == 0
            && stdout.contains("Status Code: 200");
        if (!ok) {
            System.err.println("Error: unexpected result: " + result);
            return 1;
        }
        return 0;
    }
}
