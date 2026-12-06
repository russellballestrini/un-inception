#!/usr/bin/env php
<?php
/**
 * Hello World Client example - real API call via our un.php library API
 *
 * Executes Python code on unsandbox and prints our result.
 *
 * Credentials: UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY env vars,
 * or ~/.unsandbox/accounts.csv (see un.php resolveCredentials).
 *
 * To run:
 *   php hello_world_client.php
 *
 * Expected output:
 *   Executing Python code...
 *   Result status: completed
 *   Output: Hello from Python!
 *
 * Exits 1 on any error (missing credentials, API error, wrong output).
 */

// un.php only runs its CLI when invoked directly, so loading it is safe.
// PHP < 8.0 rejects a shebang line ahead of `namespace` in included files,
// so on 7.4 we strip our shebang before evaluating our SDK source.
$unPhp = __DIR__ . '/../src/un.php';
if (PHP_VERSION_ID >= 80000) {
    require_once $unPhp;
} else {
    $src = file_get_contents($unPhp);
    if ($src === false) {
        fwrite(STDERR, "Error: cannot read {$unPhp}\n");
        exit(1);
    }
    if (strncmp($src, '#!', 2) === 0) {
        $src = (string)substr($src, strpos($src, "\n") + 1);
    }
    eval('?>' . $src);
}

use Unsandbox\Unsandbox;
use Unsandbox\ApiException;
use Unsandbox\CredentialsException;

echo "Executing Python code...\n";

try {
    $client = new Unsandbox();
    $result = $client->executeCode('python', 'print("Hello from Python!")');
} catch (CredentialsException $e) {
    fwrite(STDERR, "Error: credentials not found: " . $e->getMessage() . "\n");
    exit(1);
} catch (ApiException $e) {
    fwrite(STDERR, "Error: API request failed (HTTP " . $e->getStatus() . "): " . $e->getMessage() . "\n");
    foreach ($e->hintLines() as $line) {
        fwrite(STDERR, $line . "\n");
    }
    exit(1);
} catch (\Throwable $e) {
    fwrite(STDERR, "Error: " . $e->getMessage() . "\n");
    exit(1);
}

// sync /execute may omit status; fall back to exit_code
$exitCode = isset($result['exit_code']) ? (int)$result['exit_code'] : null;
$status = $result['status'] ?? ($exitCode === 0 ? 'completed' : 'failed');
$stdout = (string)($result['stdout'] ?? '');

echo "Result status: " . $status . "\n";
echo "Output: " . trim($stdout) . "\n";

if ($status !== 'completed' || ($exitCode !== null && $exitCode !== 0) || trim($stdout) !== 'Hello from Python!') {
    $stderr = (string)($result['stderr'] ?? '');
    if ($stderr !== '') {
        fwrite(STDERR, "stderr: " . $stderr . "\n");
    }
    fwrite(STDERR, "Error: unexpected result\n");
    exit(1);
}
exit(0);
