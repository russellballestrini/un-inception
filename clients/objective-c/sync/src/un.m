// PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
//
// This is free public domain software for the public good of a permacomputer hosted
// at permacomputer.com - an always-on computer by the people, for the people. One
// which is durable, easy to repair, and distributed like tap water for machine
// learning intelligence.
//
// The permacomputer is community-owned infrastructure optimized around four values:
//
//   TRUTH    - First principles, math & science, open source code freely distributed
//   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
//   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
//   LOVE     - Be yourself without hurting others, cooperation through natural law
//
// This software contributes to that vision by enabling code execution across 42+
// programming languages through a unified interface, accessible to all. Code is
// seeds to sprout on any abandoned technology.
//
// Learn more: https://www.permacomputer.com
//
// Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
// software, either in source code form or as a compiled binary, for any purpose,
// commercial or non-commercial, and by any means.
//
// NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
//
// That said, our permacomputer's digital membrane stratum continuously runs unit,
// integration, and functional tests on all of it's own software - with our
// permacomputer monitoring itself, repairing itself, with minimal human in the
// loop guidance. Our agents do their best.
//
// Copyright 2025 TimeHexOn & foxhop & russell@unturf
// https://www.timehexon.com
// https://www.foxhop.net
// https://www.unturf.com/software
//
// unsandbox SDK for Objective-C - Execute code in secure sandboxes
// https://unsandbox.com | https://api.unsandbox.com/openapi
//
// Library Usage:
//   #import "un.m"  // or as header
//   UNClient *client = [[UNClient alloc] init];
//   NSDictionary *result = [client execute:@"python" code:@"print('Hello')"];
//   NSLog(@"%@", result[@"stdout"]);
//
// CLI Usage:
//   ./un.m script.py
//   ./un.m -s python 'print("Hello")'
//   ./un.m session --shell python3
//
// Authentication (in priority order):
//   1. UNClient initWithPublicKey:secretKey: constructor arguments
//   2. --account N flag -> accounts.csv row N (bypasses env vars)
//   3. Environment variables: UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY
//   4. Config file: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT)
//   5. ./accounts.csv row 0

#import <Foundation/Foundation.h>
#if defined(__APPLE__) || __has_include(<CommonCrypto/CommonHMAC.h>)
#import <CommonCrypto/CommonHMAC.h>
#import <CommonCrypto/CommonDigest.h>
#define UN_SHA256(data, len, out) CC_SHA256((data), (CC_LONG)(len), (out))
#else
// Non-Apple (GNUstep): HMAC-SHA256 via OpenSSL libcrypto (link with -lcrypto)
#include <openssl/evp.h>
#include <openssl/hmac.h>
#define CC_SHA256_DIGEST_LENGTH 32
#define kCCHmacAlgSHA256 0
#define CCHmac(alg, key, keyLen, data, dataLen, out) \
    HMAC(EVP_sha256(), (key), (int)(keyLen), (const unsigned char*)(data), (dataLen), (out), NULL)
#define UN_SHA256(data, len, out) EVP_Digest((data), (len), (out), NULL, EVP_sha256(), NULL)
#endif
#include <fcntl.h>
#include <unistd.h>
#include <sys/stat.h>

// ============================================================================
// Configuration
// ============================================================================

// API base: UNSANDBOX_API_URL (default https://api.unsandbox.com), no trailing slash.
static NSString* UNApiBase(void) {
    static NSString* base = nil;
    if (!base) {
        NSString* env = [[[NSProcessInfo processInfo] environment] objectForKey:@"UNSANDBOX_API_URL"];
        NSString* b = ([env length] > 0) ? env : @"https://api.unsandbox.com";
        while ([b hasSuffix:@"/"]) b = [b substringToIndex:[b length] - 1];
        base = [b copy];
    }
    return base;
}
#define UN_API_BASE UNApiBase()
// Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com, no trailing slash)
static NSString* UNPortalBase(void) {
    static NSString* base = nil;
    if (!base) {
        NSString* env = [[[NSProcessInfo processInfo] environment] objectForKey:@"UNSANDBOX_PORTAL_URL"];
        NSString* b = ([env length] > 0) ? env : @"https://unsandbox.com";
        while ([b hasSuffix:@"/"]) b = [b substringToIndex:[b length] - 1];
        base = [b copy];
    }
    return base;
}
#define UN_PORTAL_BASE UNPortalBase()
static const NSInteger UN_DEFAULT_TIMEOUT = 300;
static const NSInteger UN_DEFAULT_TTL = 60;
static const NSInteger UN_LANGUAGES_CACHE_TTL = 3600;  // 1 hour in seconds

// Polling delays (ms) - exponential backoff
static const int UN_POLL_DELAYS[] = {300, 450, 700, 900, 650, 1600, 2000};
static const int UN_POLL_DELAYS_COUNT = 7;

// ANSI colors
static NSString* const BLUE = @"\033[34m";
static NSString* const RED = @"\033[31m";
static NSString* const GREEN = @"\033[32m";
static NSString* const YELLOW = @"\033[33m";
static NSString* const RESET = @"\033[0m";

// ============================================================================
// Extension to Language Mapping
// ============================================================================

/**
 * Returns mapping from file extensions to language identifiers.
 */
NSDictionary* UNGetExtMap(void) {
    // Mirrors detect_language_from_extension() in clients/c/src/un.c (case-sensitive)
    return @{
        @"py": @"python", @"js": @"javascript", @"mjs": @"javascript", @"cjs": @"javascript",
        @"ts": @"typescript", @"rb": @"ruby", @"php": @"php", @"pl": @"perl",
        @"pm": @"perl", @"raku": @"raku", @"rakumod": @"raku", @"p6": @"raku",
        @"pl6": @"raku", @"sh": @"bash", @"bash": @"bash", @"r": @"r",
        @"R": @"r", @"lua": @"lua", @"go": @"go", @"rs": @"rust",
        @"c": @"c", @"cpp": @"cpp", @"cc": @"cpp", @"cxx": @"cpp",
        @"java": @"java", @"kt": @"kotlin", @"kts": @"kotlin", @"m": @"objc",
        @"cs": @"csharp", @"fs": @"fsharp", @"fsx": @"fsharp", @"hs": @"haskell",
        @"ml": @"ocaml", @"clj": @"clojure", @"scm": @"scheme", @"ss": @"scheme",
        @"erl": @"erlang", @"ex": @"elixir", @"exs": @"elixir", @"jl": @"julia",
        @"d": @"d", @"nim": @"nim", @"zig": @"zig", @"v": @"v",
        @"cr": @"crystal", @"dart": @"dart", @"groovy": @"groovy", @"f": @"fortran",
        @"f90": @"fortran", @"f95": @"fortran", @"f03": @"fortran", @"f08": @"fortran",
        @"lisp": @"commonlisp", @"cl": @"commonlisp", @"lsp": @"lumbda", @"cob": @"cobol",
        @"cbl": @"cobol", @"tcl": @"tcl", @"awk": @"awk", @"pro": @"prolog",
        @"p": @"prolog", @"4th": @"forth", @"forth": @"forth", @"fth": @"forth",
        @"ps1": @"powershell"
    };
}

// ============================================================================
// Error Classes
// ============================================================================

/**
 * UNError - Base error class for unsandbox SDK errors.
 */
@interface UNError : NSError
+ (instancetype)errorWithMessage:(NSString*)message;
@end

@implementation UNError
+ (instancetype)errorWithMessage:(NSString*)message {
    return [self errorWithDomain:@"com.unsandbox" code:1 userInfo:@{NSLocalizedDescriptionKey: message}];
}
@end

/**
 * UNAuthenticationError - Invalid or missing credentials.
 */
@interface UNAuthenticationError : UNError
@end

@implementation UNAuthenticationError
@end

/**
 * UNExecutionError - Code execution failed.
 */
@interface UNExecutionError : UNError
@property (nonatomic) int exitCode;
@property (nonatomic, strong) NSString* stderr;
@end

@implementation UNExecutionError
@end

/**
 * UNAPIError - API request failed.
 */
@interface UNAPIError : UNError
@property (nonatomic) NSInteger statusCode;
@property (nonatomic, strong) NSString* response;
@end

@implementation UNAPIError
@end

/**
 * UNTimeoutError - Execution or polling timed out.
 */
@interface UNTimeoutError : UNError
@end

@implementation UNTimeoutError
@end

// ============================================================================
// HTTP Transport (redirects disabled)
// ============================================================================

/**
 * Never follow redirects: our HMAC headers (Authorization, X-Signature) must
 * not leak to another host. The 3xx response is handed back to the caller.
 */
@interface UNNoRedirectDelegate : NSObject <NSURLSessionTaskDelegate>
@end

@implementation UNNoRedirectDelegate
- (void)URLSession:(NSURLSession*)session task:(NSURLSessionTask*)task
    willPerformHTTPRedirection:(NSHTTPURLResponse*)response
                    newRequest:(NSURLRequest*)request
             completionHandler:(void (^)(NSURLRequest*))completionHandler {
    completionHandler(nil);
}
@end

/** Shared session for every API/portal request; redirects disabled. */
static NSURLSession* UNSharedSession(void) {
    static NSURLSession* session = nil;
    static dispatch_once_t once;
    dispatch_once(&once, ^{
        session = [NSURLSession sessionWithConfiguration:[NSURLSessionConfiguration defaultSessionConfiguration]
                                                delegate:[[UNNoRedirectDelegate alloc] init]
                                           delegateQueue:nil];
    });
    return session;
}

/**
 * Blocking request over UNSharedSession (replaces the deprecated
 * NSURLConnection sendSynchronousRequest, which always follows redirects).
 */
NSData* UNSendSynchronousRequest(NSURLRequest* request, NSHTTPURLResponse** outResponse, NSError** outError) {
    __block NSData* result = nil;
    __block NSURLResponse* resp = nil;
    __block NSError* err = nil;
    dispatch_semaphore_t sem = dispatch_semaphore_create(0);
    [[UNSharedSession() dataTaskWithRequest:request
                          completionHandler:^(NSData* d, NSURLResponse* r, NSError* e) {
        result = d;
        resp = r;
        err = e;
        dispatch_semaphore_signal(sem);
    }] resume];
    dispatch_semaphore_wait(sem, DISPATCH_TIME_FOREVER);
    if (outResponse) *outResponse = [resp isKindOfClass:[NSHTTPURLResponse class]] ? (NSHTTPURLResponse*)resp : nil;
    if (outError) *outError = err;
    return result;
}

// ============================================================================
// API Error Details (402 / 403 / 429)
// ============================================================================

static NSString* UNNonEmptyString(id v) {
    return ([v isKindOfClass:[NSString class]] && [(NSString*)v length] > 0) ? v : nil;
}

/** Retry-After header (case-insensitive lookup; works on GNUstep and older macOS). */
NSString* UNRetryAfterHeader(NSHTTPURLResponse* response) {
    NSDictionary* headers = [response allHeaderFields];
    for (id k in headers) {
        if ([k isKindOfClass:[NSString class]] && [(NSString*)k caseInsensitiveCompare:@"Retry-After"] == NSOrderedSame) {
            id v = headers[k];
            return [v isKindOfClass:[NSString class]] ? v : [v description];
        }
    }
    return nil;
}

/** Parse an error body as a JSON object; nil on anything else. */
NSDictionary* UNParseErrorBody(NSData* body) {
    if (!body || [body length] == 0) return nil;
    id obj = [NSJSONSerialization JSONObjectWithData:body options:0 error:nil];
    return [obj isKindOfClass:[NSDictionary class]] ? obj : nil;
}

/** Our API's message (body "message", else "error"), or nil. */
NSString* UNExtractApiMessage(NSDictionary* json) {
    return UNNonEmptyString(json[@"message"]) ?: UNNonEmptyString(json[@"error"]);
}

/** Top-up URL: buy_credit_url, else fund.card_url, else topup_url. */
NSString* UNExtractUpgradeUrl(NSDictionary* json) {
    NSString* url = UNNonEmptyString(json[@"buy_credit_url"]);
    if (!url && [json[@"fund"] isKindOfClass:[NSDictionary class]]) {
        url = UNNonEmptyString(json[@"fund"][@"card_url"]);
    }
    return url ?: UNNonEmptyString(json[@"topup_url"]);
}

/** Retry hint in seconds: Retry-After header, else body retry_after_s / retry_after; -1 if unknown. */
NSInteger UNExtractRetryAfter(NSString* header, NSDictionary* json) {
    if ([header length] > 0) {
        NSScanner* sc = [NSScanner scannerWithString:header];
        NSInteger v = 0;
        if ([sc scanInteger:&v] && [sc isAtEnd] && v >= 0) return v;
        // HTTP-date form: fall through to body hint
    }
    for (NSString* k in @[@"retry_after_s", @"retry_after"]) {
        id v = json[k];
        if ([v isKindOfClass:[NSNumber class]] || [v isKindOfClass:[NSString class]]) {
            double d = [v doubleValue];
            if (d >= 0) return (NSInteger)ceil(d);
        }
    }
    return -1;
}

/** True for 402, and for 403 responses that ask for credit/payment. */
BOOL UNIsCreditRequired(NSInteger status, NSDictionary* json) {
    if (status == 402) return YES;
    if (status != 403) return NO;
    if (UNExtractUpgradeUrl(json)) return YES;
    for (NSString* k in @[@"error", @"code"]) {
        id v = json[k];
        if (!v || v == [NSNull null]) continue;
        NSString* str = [[v description] lowercaseString];
        if ([str rangeOfString:@"credit"].location != NSNotFound ||
            [str rangeOfString:@"payment"].location != NSNotFound ||
            [str rangeOfString:@"insufficient"].location != NSNotFound) return YES;
    }
    return NO;
}

/**
 * Library error dictionary for a failed HTTP response: error (raw body),
 * status_code, plus api_message, upgrade_url, retry_after_s,
 * credit_required and rate_limited when they apply.
 */
NSDictionary* UNErrorResult(NSInteger status, NSData* body, NSHTTPURLResponse* response) {
    NSDictionary* json = UNParseErrorBody(body);
    NSString* raw = body ? [[NSString alloc] initWithData:body encoding:NSUTF8StringEncoding] : nil;
    NSMutableDictionary* out = [NSMutableDictionary dictionary];
    out[@"error"] = [raw length] ? raw : [NSString stringWithFormat:@"HTTP %ld", (long)status];
    out[@"status_code"] = @(status);
    NSString* msg = UNExtractApiMessage(json);
    if (msg) out[@"api_message"] = msg;
    NSString* url = UNExtractUpgradeUrl(json);
    if (url) out[@"upgrade_url"] = url;
    NSInteger retry = UNExtractRetryAfter(UNRetryAfterHeader(response), json);
    if (retry >= 0) out[@"retry_after_s"] = @(retry);
    out[@"credit_required"] = @(UNIsCreditRequired(status, json));
    out[@"rate_limited"] = @(status == 429);
    return out;
}

/**
 * CLI: for 402, credit-required 403, and 429 print our API message, the
 * top-up URL, and the retry hint to stderr. Returns YES when it printed.
 */
BOOL UNPrintErrorHint(NSInteger status, NSDictionary* json, NSString* retryAfterHeader) {
    if (!(status == 402 || status == 429 || UNIsCreditRequired(status, json))) return NO;
    NSString* msg = UNExtractApiMessage(json);
    if (msg) fprintf(stderr, "Error: %s (HTTP %ld)\n", [msg UTF8String], (long)status);
    else if (status == 429) fprintf(stderr, "Error: Too many requests (HTTP 429). Please wait and try again.\n");
    else fprintf(stderr, "Error: Payment required (HTTP %ld)\n", (long)status);
    NSString* url = UNExtractUpgradeUrl(json);
    if (url) fprintf(stderr, "Top up credit: %s\n", [url UTF8String]);
    if (status == 429) {
        NSInteger retry = UNExtractRetryAfter(retryAfterHeader, json);
        if (retry >= 0) fprintf(stderr, "Retry after %lds\n", (long)retry);
    }
    return YES;
}

// ============================================================================
// HMAC Authentication
// ============================================================================

/**
 * Generate HMAC-SHA256 signature in hex format.
 *
 * @param key The secret key for HMAC
 * @param message The message to sign
 * @return Hex-encoded signature string
 */
NSString* UNHmacSha256Hex(NSString* key, NSString* message) {
    const char* cKey = [key UTF8String];
    const char* cMessage = [message UTF8String];
    unsigned char digest[CC_SHA256_DIGEST_LENGTH];

    CCHmac(kCCHmacAlgSHA256, cKey, strlen(cKey), cMessage, strlen(cMessage), digest);

    NSMutableString* hex = [NSMutableString stringWithCapacity:CC_SHA256_DIGEST_LENGTH * 2];
    for (int i = 0; i < CC_SHA256_DIGEST_LENGTH; i++) {
        [hex appendFormat:@"%02x", digest[i]];
    }
    return hex;
}

/**
 * Compute API request signature.
 * Signature = HMAC-SHA256(secret_key, "timestamp:METHOD:path:body")
 *
 * @param secretKey API secret key
 * @param timestamp Unix timestamp
 * @param method HTTP method (GET, POST, etc.)
 * @param path API endpoint path
 * @param body Request body (empty string if none)
 * @return Hex-encoded signature
 */
NSString* UNComputeSignature(NSString* secretKey, long timestamp, NSString* method, NSString* path, NSString* body) {
    // The server verifies against the request path without the query string
    // (conn.request_path), so sign only the part before '?'.
    NSString* signPath = [[path componentsSeparatedByString:@"?"] firstObject];
    NSString* message = [NSString stringWithFormat:@"%ld:%@:%@:%@", timestamp, method, signPath, body ?: @""];
    return UNHmacSha256Hex(secretKey, message);
}

// ============================================================================
// Credentials Loading
// ============================================================================

// Home directory: $HOME when set (GNUstep's NSHomeDirectory() ignores it), else NSHomeDirectory().
static NSString* UNHomeDirectory(void) {
    NSString* home = [[[NSProcessInfo processInfo] environment] objectForKey:@"HOME"];
    return [home length] > 0 ? home : NSHomeDirectory();
}

// Global account index: -1 means not set (use env vars / default CSV row).
// Set by main() when --account N is parsed.
static NSInteger g_accountIndex = -1;

// Global target OS from --os: nil means not given (no "os" key is sent).
// Set by main() after validation, so it is always "linux" or "freebsd".
static NSString* g_targetOS = nil;

/**
 * Validate a target OS name case-insensitively.
 * Returns "linux" or "freebsd"; anything else (including "" or nil)
 * returns nil and sets *errorMessage.
 */
static NSString* UNNormalizeOS(NSString* value, NSString** errorMessage) {
    NSString* lower = [value lowercaseString];
    if ([lower isEqualToString:@"linux"] || [lower isEqualToString:@"freebsd"]) {
        return lower;
    }
    if (errorMessage) {
        *errorMessage = [value length] == 0
            ? @"--os requires a value: linux or freebsd"
            : [NSString stringWithFormat:@"invalid --os '%@' (expected linux or freebsd)", value];
    }
    return nil;
}

/**
 * Load public_key,secret_key from a CSV file at the given row index (0-based,
 * skipping blank lines and comment lines starting with '#').
 *
 * @param csvPath  Path to the CSV file
 * @param rowIndex Zero-based data row to read
 * @param outPk    Output: public key string (nil if not found)
 * @param outSk    Output: secret key string (nil if not found)
 */
void UNLoadCredentialsFromCSV(NSString* csvPath, NSInteger rowIndex, NSString** outPk, NSString** outSk) {
    *outPk = nil;
    *outSk = nil;
    NSFileManager* fm = [NSFileManager defaultManager];
    if (![fm fileExistsAtPath:csvPath]) return;

    NSString* content = [NSString stringWithContentsOfFile:csvPath encoding:NSUTF8StringEncoding error:nil];
    if (!content) return;

    NSArray* lines = [content componentsSeparatedByString:@"\n"];
    NSInteger dataIndex = 0;
    for (NSString* line in lines) {
        NSString* trimmed = [line stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceAndNewlineCharacterSet]];
        if ([trimmed length] == 0 || [trimmed hasPrefix:@"#"]) continue;
        if (dataIndex == rowIndex) {
            NSArray* parts = [trimmed componentsSeparatedByString:@","];
            if ([parts count] >= 2) {
                *outPk = [parts[0] stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceCharacterSet]];
                *outSk = [parts[1] stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceCharacterSet]];
            }
            return;
        }
        dataIndex++;
    }
}

/**
 * Get API credentials from environment or config file.
 *
 * Priority order:
 *   1. Function arguments (argPublicKey / argSecretKey)
 *   2. g_accountIndex >= 0 -> accounts.csv row N (bypasses env vars)
 *   3. Environment variables: UNSANDBOX_PUBLIC_KEY + UNSANDBOX_SECRET_KEY
 *   4. ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env var)
 *   5. ./accounts.csv row 0
 *
 * @param publicKey Output public key
 * @param secretKey Output secret key
 * @param argPublicKey Optional public key from arguments
 * @param argSecretKey Optional secret key from arguments
 * @param error Error output
 * @return YES if credentials found, NO otherwise
 */
BOOL UNGetCredentials(NSString** publicKey, NSString** secretKey, NSString* argPublicKey, NSString* argSecretKey, NSError** error) {
    // Priority 1: Function arguments
    if (argPublicKey && argSecretKey && [argPublicKey length] > 0 && [argSecretKey length] > 0) {
        *publicKey = argPublicKey;
        *secretKey = argSecretKey;
        return YES;
    }

    // Priority 2: --account N -> accounts.csv row N (bypasses env vars)
    if (g_accountIndex >= 0) {
        NSString* home = UNHomeDirectory();
        NSString* homeCsv = [home stringByAppendingPathComponent:@".unsandbox/accounts.csv"];
        UNLoadCredentialsFromCSV(homeCsv, g_accountIndex, publicKey, secretKey);
        if (*publicKey && [*publicKey length] > 0) return YES;
        UNLoadCredentialsFromCSV(@"accounts.csv", g_accountIndex, publicKey, secretKey);
        if (*publicKey && [*publicKey length] > 0) return YES;
        if (error) {
            *error = [UNAuthenticationError errorWithMessage:
                [NSString stringWithFormat:@"No credentials found for account index %ld in accounts.csv", (long)g_accountIndex]];
        }
        return NO;
    }

    // Priority 3: Environment variables
    *publicKey = [[[NSProcessInfo processInfo] environment] objectForKey:@"UNSANDBOX_PUBLIC_KEY"];
    *secretKey = [[[NSProcessInfo processInfo] environment] objectForKey:@"UNSANDBOX_SECRET_KEY"];

    if (*publicKey && *secretKey && [*publicKey length] > 0 && [*secretKey length] > 0) {
        return YES;
    }

    // Fall back to legacy UNSANDBOX_API_KEY
    NSString* oldKey = [[[NSProcessInfo processInfo] environment] objectForKey:@"UNSANDBOX_API_KEY"];
    if (oldKey && [oldKey length] > 0) {
        *publicKey = oldKey;
        *secretKey = oldKey;
        return YES;
    }

    // Priority 4: Config file ~/.unsandbox/accounts.csv (default row)
    NSString* home = UNHomeDirectory();
    NSString* accountIndexStr = [[[NSProcessInfo processInfo] environment] objectForKey:@"UNSANDBOX_ACCOUNT"];
    NSInteger defaultIndex = accountIndexStr ? [accountIndexStr integerValue] : 0;
    NSString* homeCsv = [home stringByAppendingPathComponent:@".unsandbox/accounts.csv"];
    UNLoadCredentialsFromCSV(homeCsv, defaultIndex, publicKey, secretKey);
    if (*publicKey && [*publicKey length] > 0) return YES;

    // Priority 5: ./accounts.csv
    UNLoadCredentialsFromCSV(@"accounts.csv", defaultIndex, publicKey, secretKey);
    if (*publicKey && [*publicKey length] > 0) return YES;

    if (error) {
        *error = [UNAuthenticationError errorWithMessage:
            @"No credentials found. Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY, "
            "or create ~/.unsandbox/accounts.csv, or pass credentials to initializer."];
    }
    return NO;
}

/**
 * Get API keys for CLI commands (exits on failure).
 */
void UNGetApiKeysCLI(NSString** publicKey, NSString** secretKey) {
    NSError* error = nil;
    if (!UNGetCredentials(publicKey, secretKey, nil, nil, &error)) {
        fprintf(stderr, "%s%s%s\n", [RED UTF8String], [[error localizedDescription] UTF8String], [RESET UTF8String]);
        exit(1);
    }
}

// ============================================================================
// Clock Drift Detection
// ============================================================================

/**
 * Check response for timestamp/clock drift errors.
 */
void UNCheckClockDrift(NSString* response) {
    NSString* responseLower = [response lowercaseString];
    if ([responseLower rangeOfString:@"timestamp"].location != NSNotFound &&
        ([responseLower rangeOfString:@"401"].location != NSNotFound ||
         [responseLower rangeOfString:@"expired"].location != NSNotFound ||
         [responseLower rangeOfString:@"invalid"].location != NSNotFound)) {
        fprintf(stderr, "%sError: Request timestamp expired (must be within 5 minutes of server time)%s\n",
                [RED UTF8String], [RESET UTF8String]);
        fprintf(stderr, "%sYour computer's clock may have drifted.%s\n",
                [YELLOW UTF8String], [RESET UTF8String]);
        fprintf(stderr, "Check your system time and sync with NTP if needed:\n");
        fprintf(stderr, "  Linux:   sudo ntpdate -s time.nist.gov\n");
        fprintf(stderr, "  macOS:   sudo sntp -sS time.apple.com\n");
        fprintf(stderr, "  Windows: w32tm /resync\n");
        exit(1);
    }
}

// ============================================================================
// Languages Cache
// ============================================================================

/**
 * Get path to languages cache file.
 */
NSString* UNLanguagesCachePath(void) {
    NSString* home = UNHomeDirectory();
    return [home stringByAppendingPathComponent:@".unsandbox/languages.json"];
}

/**
 * Check if languages cache is valid (less than 1 hour old).
 */
BOOL UNIsCacheValid(void) {
    NSFileManager* fm = [NSFileManager defaultManager];
    NSString* cachePath = UNLanguagesCachePath();

    if (![fm fileExistsAtPath:cachePath]) {
        return NO;
    }

    NSError* error = nil;
    NSDictionary* attrs = [fm attributesOfItemAtPath:cachePath error:&error];
    if (error) {
        return NO;
    }

    NSDate* modDate = attrs[NSFileModificationDate];
    NSTimeInterval age = -[modDate timeIntervalSinceNow];
    return age < UN_LANGUAGES_CACHE_TTL;
}

/**
 * Read languages from cache file.
 */
NSDictionary* UNReadLanguagesCache(void) {
    NSString* cachePath = UNLanguagesCachePath();
    NSFileManager* fm = [NSFileManager defaultManager];

    if (![fm fileExistsAtPath:cachePath]) {
        return nil;
    }

    NSData* data = [NSData dataWithContentsOfFile:cachePath];
    if (!data) {
        return nil;
    }

    NSError* error = nil;
    NSDictionary* result = [NSJSONSerialization JSONObjectWithData:data options:0 error:&error];
    return error ? nil : result;
}

/**
 * Write languages to cache file.
 */
void UNWriteLanguagesCache(NSDictionary* data) {
    NSString* cachePath = UNLanguagesCachePath();
    NSString* cacheDir = [cachePath stringByDeletingLastPathComponent];
    NSFileManager* fm = [NSFileManager defaultManager];

    // Create directory if needed
    if (![fm fileExistsAtPath:cacheDir]) {
        [fm createDirectoryAtPath:cacheDir withIntermediateDirectories:YES attributes:nil error:nil];
    }

    NSError* error = nil;
    NSData* jsonData = [NSJSONSerialization dataWithJSONObject:data options:0 error:&error];
    if (!error && jsonData) {
        [jsonData writeToFile:cachePath atomically:YES];
    }
}

// ============================================================================
// Language Detection
// ============================================================================

/**
 * Map an interpreter basename to a language; mirrors
 * shebang_interpreter_language() in clients/c/src/un.c. A trailing version
 * suffix (digits, dots, dashes) is stripped on a second pass
 * ("python3.12" -> python, "gforth-0.7" -> forth).
 */
static NSString* UNShebangInterpreterLanguage(NSString* name) {
    static NSDictionary* map = nil;
    static dispatch_once_t once;
    dispatch_once(&once, ^{
        map = @{
            @"perl6": @"raku", @"raku": @"raku", @"rakudo": @"raku",
            @"perl": @"perl",
            @"python": @"python", @"python2": @"python", @"python3": @"python",
            @"pypy": @"python", @"pypy3": @"python",
            @"node": @"javascript", @"nodejs": @"javascript",
            @"tsx": @"typescript", @"ts-node": @"typescript",
            @"deno": @"deno",
            @"lumbda": @"lumbda", @"lumbda-py": @"lumbda", @"lumbda-asm": @"lumbda",
            @"pwsh": @"powershell", @"powershell": @"powershell",
            @"Rscript": @"r",
            @"escript": @"erlang",
            @"elixir": @"elixir",
            @"ruby": @"ruby",
            @"php": @"php",
            @"lua": @"lua", @"luajit": @"lua",
            @"bash": @"bash", @"sh": @"bash",
            @"tclsh": @"tcl", @"wish": @"tcl",
            @"guile": @"scheme", @"scheme": @"scheme",
            @"sbcl": @"commonlisp", @"clisp": @"commonlisp",
            @"clojure": @"clojure", @"bb": @"clojure",
            @"crystal": @"crystal",
            @"groovy": @"groovy",
            @"awk": @"awk", @"gawk": @"awk", @"mawk": @"awk", @"nawk": @"awk",
            @"julia": @"julia",
            @"dart": @"dart",
            @"kotlin": @"kotlin",
            @"swipl": @"prolog",
            @"gforth": @"forth",
            @"ocaml": @"ocaml",
            @"runhaskell": @"haskell", @"runghc": @"haskell"
        };
    });
    NSString* lang = map[name];
    if (lang) return lang;
    NSUInteger len = [name length];
    NSUInteger stripped = len;
    while (stripped > 0) {
        unichar ch = [name characterAtIndex:stripped - 1];
        if (!((ch >= '0' && ch <= '9') || ch == '.' || ch == '-')) break;
        stripped--;
    }
    if (stripped == len || stripped == 0) return nil;
    return map[[name substringToIndex:stripped]];
}

/**
 * Detect language from line 1 of source code when it starts with "#!".
 * Handles direct paths ("#!/usr/bin/python3") and env style
 * ("#!/usr/bin/env python3", "#!/usr/bin/env -S deno run").
 */
NSString* UNDetectLanguageFromShebang(NSString* code) {
    if (![code hasPrefix:@"#!"]) return nil;
    NSString* line = [code substringFromIndex:2];
    NSRange eol = [line rangeOfCharacterFromSet:[NSCharacterSet characterSetWithCharactersInString:@"\r\n"]];
    if (eol.location != NSNotFound) line = [line substringToIndex:eol.location];
    NSArray* parts = [line componentsSeparatedByCharactersInSet:[NSCharacterSet characterSetWithCharactersInString:@" \t"]];
    BOOL viaEnv = NO;
    for (NSString* part in parts) {
        if ([part length] == 0) continue;
        NSString* tok = part;
        if (viaEnv) {
            if ([tok hasPrefix:@"-"]) {
                // "-S" may be glued to its command: "-Sdeno"
                if ([tok length] > 2 && [tok characterAtIndex:1] == 'S') tok = [tok substringFromIndex:2];
                else continue;
            } else if ([tok rangeOfString:@"="].location != NSNotFound) {
                continue;  // env VAR=value assignment
            }
        }
        NSRange slash = [tok rangeOfString:@"/" options:NSBackwardsSearch];
        NSString* base = slash.location == NSNotFound ? tok : [tok substringFromIndex:slash.location + 1];
        if ([base length] == 0) return nil;
        if (!viaEnv && [base isEqualToString:@"env"]) {
            viaEnv = YES;
            continue;
        }
        return UNShebangInterpreterLanguage(base);
    }
    return nil;
}

/**
 * Detect programming language from file extension or shebang.
 *
 * @param filename Path to source file
 * @return Language identifier or nil if undetected
 */
NSString* UNDetectLanguage(NSString* filename) {
    NSString* ext = [filename pathExtension];
    NSDictionary* langMap = UNGetExtMap();

    NSString* language = langMap[ext];
    if (language) {
        return language;
    }

    // Try reading shebang
    NSFileManager* fm = [NSFileManager defaultManager];
    if ([fm fileExistsAtPath:filename]) {
        NSString* content = [NSString stringWithContentsOfFile:filename encoding:NSUTF8StringEncoding error:nil];
        if (content) {
            NSString* fromShebang = UNDetectLanguageFromShebang(content);
            if (fromShebang) return fromShebang;
        }
    }

    return nil;
}

// ============================================================================
// UNClient Class - Main SDK Interface
// ============================================================================

/**
 * UNClient - Unsandbox API client with stored credentials.
 *
 * Example usage:
 *   UNClient *client = [[UNClient alloc] init];
 *   NSDictionary *result = [client execute:@"python" code:@"print('Hello')"];
 *   NSLog(@"Output: %@", result[@"stdout"]);
 *
 *   // Or with explicit credentials:
 *   UNClient *client = [[UNClient alloc] initWithPublicKey:@"unsb-pk-..." secretKey:@"unsb-sk-..."];
 */
@interface UNClient : NSObject

@property (nonatomic, strong, readonly) NSString* publicKey;
@property (nonatomic, strong, readonly) NSString* secretKey;

/**
 * Initialize client with automatic credential loading.
 * Loads from environment variables or ~/.unsandbox/accounts.csv
 */
- (instancetype)init;

/**
 * Initialize client with explicit credentials.
 *
 * @param publicKey API public key (unsb-pk-...)
 * @param secretKey API secret key (unsb-sk-...)
 */
- (instancetype)initWithPublicKey:(NSString*)publicKey secretKey:(NSString*)secretKey;

/**
 * Execute code synchronously.
 *
 * @param language Programming language (python, javascript, go, rust, etc.)
 * @param code Source code to execute
 * @return Dictionary with stdout, stderr, exit_code, job_id
 */
- (NSDictionary*)execute:(NSString*)language code:(NSString*)code;

/**
 * Execute code with options.
 *
 * @param language Programming language
 * @param code Source code
 * @param options Dictionary with optional keys: env, input_files, network_mode, ttl, vcpu, return_artifact,
 *                os ("linux" or "freebsd", case-insensitive; omitted = API default linux)
 * @return Dictionary with stdout, stderr, exit_code, job_id
 */
- (NSDictionary*)execute:(NSString*)language code:(NSString*)code options:(NSDictionary*)options;

/**
 * Execute code asynchronously. Returns immediately with job_id.
 *
 * @param language Programming language
 * @param code Source code
 * @param options Optional execution options
 * @return Dictionary with job_id, status ("pending")
 */
- (NSDictionary*)executeAsync:(NSString*)language code:(NSString*)code options:(NSDictionary*)options;

/**
 * Execute code with automatic language detection from shebang.
 *
 * @param code Source code with shebang (e.g., #!/usr/bin/env python3)
 * @return Dictionary with detected_language, stdout, stderr, etc.
 */
- (NSDictionary*)run:(NSString*)code;

/**
 * Execute with auto-detect, asynchronously.
 *
 * @param code Source code with shebang
 * @return Dictionary with job_id, detected_language, status
 */
- (NSDictionary*)runAsync:(NSString*)code;

/**
 * Get job status and results.
 *
 * @param jobId Job ID from executeAsync or runAsync
 * @return Dictionary with job_id, status, result (if completed)
 */
- (NSDictionary*)getJob:(NSString*)jobId;

/**
 * Wait for job completion with exponential backoff polling.
 *
 * @param jobId Job ID to wait for
 * @return Final job result dictionary
 */
- (NSDictionary*)wait:(NSString*)jobId;

/**
 * Wait for job with max polls limit.
 *
 * @param jobId Job ID to wait for
 * @param maxPolls Maximum number of poll attempts
 * @return Final job result dictionary
 */
- (NSDictionary*)wait:(NSString*)jobId maxPolls:(int)maxPolls;

/**
 * Cancel a running job.
 *
 * @param jobId Job ID to cancel
 * @return Dictionary with partial output collected before cancellation
 */
- (NSDictionary*)cancelJob:(NSString*)jobId;

/**
 * List all active jobs for this API key.
 *
 * @return Array of job summary dictionaries
 */
- (NSArray*)listJobs;

/**
 * Generate images from text prompt.
 *
 * @param prompt Text description of the image to generate
 * @return Dictionary with images array, created_at
 */
- (NSDictionary*)image:(NSString*)prompt;

/**
 * Generate images with options.
 *
 * @param prompt Text prompt
 * @param options Dictionary with optional keys: model, size, quality, n
 * @return Dictionary with images array
 */
- (NSDictionary*)image:(NSString*)prompt options:(NSDictionary*)options;

/**
 * Get list of supported programming languages.
 * Results are cached in ~/.unsandbox/languages.json for 1 hour.
 *
 * @return Dictionary with languages array, count, aliases
 */
- (NSDictionary*)languages;

/**
 * Make authenticated API request.
 *
 * @param endpoint API endpoint (e.g., /execute)
 * @param method HTTP method
 * @param data Request body dictionary (or nil)
 * @return Response dictionary
 */
- (NSDictionary*)apiRequest:(NSString*)endpoint method:(NSString*)method data:(NSDictionary*)data;

/**
 * Make API request with text/plain body.
 */
- (NSDictionary*)apiRequestText:(NSString*)endpoint method:(NSString*)method body:(NSString*)body;

@end

@implementation UNClient

- (instancetype)init {
    self = [super init];
    if (self) {
        NSString* pk = nil;
        NSString* sk = nil;
        NSError* error = nil;
        if (!UNGetCredentials(&pk, &sk, nil, nil, &error)) {
            @throw [NSException exceptionWithName:@"UNAuthenticationError"
                                           reason:[error localizedDescription]
                                         userInfo:nil];
        }
        _publicKey = pk;
        _secretKey = sk;
    }
    return self;
}

- (instancetype)initWithPublicKey:(NSString*)publicKey secretKey:(NSString*)secretKey {
    self = [super init];
    if (self) {
        _publicKey = publicKey;
        _secretKey = secretKey;
    }
    return self;
}

- (NSDictionary*)apiRequest:(NSString*)endpoint method:(NSString*)method data:(NSDictionary*)data {
    NSString* urlString = [UN_API_BASE stringByAppendingString:endpoint];
    NSURL* url = [NSURL URLWithString:urlString];
    NSMutableURLRequest* request = [NSMutableURLRequest requestWithURL:url];
    [request setHTTPMethod:method];
    [request setTimeoutInterval:UN_DEFAULT_TIMEOUT];

    // Prepare body
    NSString* bodyString = @"";
    if (data) {
        NSError* error = nil;
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:data options:0 error:&error];
        if (error) {
            return @{@"error": [error localizedDescription]};
        }
        bodyString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        [request setHTTPBody:jsonData];
    }

    // Generate timestamp and signature
    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    NSString* signature = UNComputeSignature(_secretKey, timestamp, method, endpoint, bodyString);

    // Set headers
    [request setValue:[@"Bearer " stringByAppendingString:_publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:signature forHTTPHeaderField:@"X-Signature"];
    [request setValue:@"application/json" forHTTPHeaderField:@"Content-Type"];

    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* responseData = UNSendSynchronousRequest(request, &response, &error);

    if (error) {
        return @{@"error": [error localizedDescription]};
    }

    if ([response statusCode] != 200 && [response statusCode] != 201) {
        // Surfaces api_message, upgrade_url (402/403), retry_after_s (429)
        return UNErrorResult([response statusCode], responseData, response);
    }

    id parsed = [NSJSONSerialization JSONObjectWithData:responseData options:0 error:&error];
    if (error) {
        return @{@"error": [error localizedDescription]};
    }
    if ([parsed isKindOfClass:[NSArray class]]) {
        return @{@"items": parsed};
    }

    return parsed;
}

- (NSDictionary*)apiRequestText:(NSString*)endpoint method:(NSString*)method body:(NSString*)body {
    NSString* urlString = [UN_API_BASE stringByAppendingString:endpoint];
    NSURL* url = [NSURL URLWithString:urlString];
    NSMutableURLRequest* request = [NSMutableURLRequest requestWithURL:url];
    [request setHTTPMethod:method];
    [request setTimeoutInterval:UN_DEFAULT_TIMEOUT];
    [request setHTTPBody:[body dataUsingEncoding:NSUTF8StringEncoding]];

    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    NSString* signature = UNComputeSignature(_secretKey, timestamp, method, endpoint, body);

    [request setValue:[@"Bearer " stringByAppendingString:_publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:signature forHTTPHeaderField:@"X-Signature"];
    [request setValue:@"text/plain" forHTTPHeaderField:@"Content-Type"];

    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* responseData = UNSendSynchronousRequest(request, &response, &error);

    if (error) {
        return @{@"error": [error localizedDescription] ?: @"Request failed"};
    }
    if ([response statusCode] != 200 && [response statusCode] != 201) {
        return UNErrorResult([response statusCode], responseData, response);
    }

    NSDictionary* result = [NSJSONSerialization JSONObjectWithData:responseData options:0 error:&error];
    return result ?: @{};
}

- (NSDictionary*)execute:(NSString*)language code:(NSString*)code {
    return [self execute:language code:code options:nil];
}

- (NSDictionary*)execute:(NSString*)language code:(NSString*)code options:(NSDictionary*)options {
    NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:@{
        @"language": language,
        @"code": code,
        @"network_mode": options[@"network_mode"] ?: @"zerotrust",
        @"ttl": options[@"ttl"] ?: @(UN_DEFAULT_TTL),
        @"vcpu": options[@"vcpu"] ?: @1
    }];

    if (options[@"env"]) payload[@"env"] = options[@"env"];
    if (options[@"input_files"]) payload[@"input_files"] = options[@"input_files"];
    if ([options[@"return_artifact"] boolValue]) payload[@"return_artifact"] = @YES;
    if (options[@"os"]) {
        NSString* osError = nil;
        NSString* os = UNNormalizeOS(options[@"os"], &osError);
        if (!os) return @{@"error": osError};
        payload[@"os"] = os;
    }

    return [self apiRequest:@"/execute" method:@"POST" data:payload];
}

- (NSDictionary*)executeAsync:(NSString*)language code:(NSString*)code options:(NSDictionary*)options {
    NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:@{
        @"language": language,
        @"code": code,
        @"network_mode": options[@"network_mode"] ?: @"zerotrust",
        @"ttl": options[@"ttl"] ?: @(UN_DEFAULT_TTL),
        @"vcpu": options[@"vcpu"] ?: @1
    }];

    if (options[@"env"]) payload[@"env"] = options[@"env"];
    if (options[@"input_files"]) payload[@"input_files"] = options[@"input_files"];
    if ([options[@"return_artifact"] boolValue]) payload[@"return_artifact"] = @YES;
    if (options[@"os"]) {
        NSString* osError = nil;
        NSString* os = UNNormalizeOS(options[@"os"], &osError);
        if (!os) return @{@"error": osError};
        payload[@"os"] = os;
    }

    return [self apiRequest:@"/execute/async" method:@"POST" data:payload];
}

- (NSDictionary*)run:(NSString*)code {
    NSString* endpoint = [NSString stringWithFormat:@"/run?ttl=%ld&network_mode=zerotrust", (long)UN_DEFAULT_TTL];
    return [self apiRequestText:endpoint method:@"POST" body:code];
}

- (NSDictionary*)runAsync:(NSString*)code {
    NSString* endpoint = [NSString stringWithFormat:@"/run/async?ttl=%ld&network_mode=zerotrust", (long)UN_DEFAULT_TTL];
    return [self apiRequestText:endpoint method:@"POST" body:code];
}

- (NSDictionary*)getJob:(NSString*)jobId {
    NSString* endpoint = [NSString stringWithFormat:@"/jobs/%@", jobId];
    return [self apiRequest:endpoint method:@"GET" data:nil];
}

- (NSDictionary*)wait:(NSString*)jobId {
    return [self wait:jobId maxPolls:100];
}

- (NSDictionary*)wait:(NSString*)jobId maxPolls:(int)maxPolls {
    NSSet* terminalStates = [NSSet setWithArray:@[@"completed", @"failed", @"timeout", @"cancelled"]];

    int rateLimitHits = 0;
    for (int i = 0; i < maxPolls; i++) {
        int delayIdx = MIN(i, UN_POLL_DELAYS_COUNT - 1);
        usleep(UN_POLL_DELAYS[delayIdx] * 1000);  // Convert ms to microseconds

        NSDictionary* result = [self getJob:jobId];
        if ([result[@"rate_limited"] boolValue]) {
            // 429: wait (Retry-After, else 2s doubling capped at 60s), max 10 in a row
            if (++rateLimitHits > 10) return result;
            NSInteger secs = result[@"retry_after_s"] ? [result[@"retry_after_s"] integerValue]
                                                      : (2L << MIN(rateLimitHits - 1, 5));
            sleep((unsigned)MIN(60L, MAX(1L, (long)secs)));
            continue;
        }
        rateLimitHits = 0;
        if (result[@"status_code"]) {
            return result;  // non-429 HTTP error: report it, don't spin
        }
        NSString* status = result[@"status"];

        if ([terminalStates containsObject:status]) {
            return result;
        }
    }

    return @{@"error": @"Max polls exceeded", @"job_id": jobId};
}

- (NSDictionary*)cancelJob:(NSString*)jobId {
    NSString* endpoint = [NSString stringWithFormat:@"/jobs/%@", jobId];
    return [self apiRequest:endpoint method:@"DELETE" data:nil];
}

- (NSArray*)listJobs {
    id result = [self apiRequest:@"/jobs" method:@"GET" data:nil];
    if ([result isKindOfClass:[NSArray class]]) return result;
    if ([result isKindOfClass:[NSDictionary class]]) {
        return result[@"jobs"] ?: result[@"items"] ?: @[];
    }
    return @[];
}

- (NSDictionary*)image:(NSString*)prompt {
    return [self image:prompt options:nil];
}

- (NSDictionary*)image:(NSString*)prompt options:(NSDictionary*)options {
    NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:@{
        @"prompt": prompt,
        @"size": options[@"size"] ?: @"1024x1024",
        @"quality": options[@"quality"] ?: @"standard",
        @"n": options[@"n"] ?: @1
    }];

    if (options[@"model"]) payload[@"model"] = options[@"model"];

    return [self apiRequest:@"/image" method:@"POST" data:payload];
}

- (NSDictionary*)languages {
    // Check cache first
    if (UNIsCacheValid()) {
        NSDictionary* cached = UNReadLanguagesCache();
        if (cached) {
            return cached;
        }
    }

    // Fetch from API
    NSDictionary* result = [self apiRequest:@"/languages" method:@"GET" data:nil];

    // Cache result (only if successful)
    if (result && !result[@"error"]) {
        UNWriteLanguagesCache(result);
    }

    return result;
}

@end

// ============================================================================
// Standalone Library Functions
// ============================================================================

/**
 * Execute code synchronously (standalone function).
 * Uses credentials from environment or config file.
 */
NSDictionary* UNExecute(NSString* language, NSString* code, NSDictionary* options) {
    UNClient* client = [[UNClient alloc] init];
    return [client execute:language code:code options:options];
}

/**
 * Execute code asynchronously (standalone function).
 */
NSDictionary* UNExecuteAsync(NSString* language, NSString* code, NSDictionary* options) {
    UNClient* client = [[UNClient alloc] init];
    return [client executeAsync:language code:code options:options];
}

/**
 * Execute with auto-detect (standalone function).
 */
NSDictionary* UNRun(NSString* code) {
    UNClient* client = [[UNClient alloc] init];
    return [client run:code];
}

/**
 * Execute async with auto-detect (standalone function).
 */
NSDictionary* UNRunAsync(NSString* code) {
    UNClient* client = [[UNClient alloc] init];
    return [client runAsync:code];
}

/**
 * Get job status (standalone function).
 */
NSDictionary* UNGetJob(NSString* jobId) {
    UNClient* client = [[UNClient alloc] init];
    return [client getJob:jobId];
}

/**
 * Wait for job completion (standalone function).
 */
NSDictionary* UNWait(NSString* jobId) {
    UNClient* client = [[UNClient alloc] init];
    return [client wait:jobId];
}

/**
 * Cancel a job (standalone function).
 */
NSDictionary* UNCancelJob(NSString* jobId) {
    UNClient* client = [[UNClient alloc] init];
    return [client cancelJob:jobId];
}

/**
 * List active jobs (standalone function).
 */
NSArray* UNListJobs(void) {
    UNClient* client = [[UNClient alloc] init];
    return [client listJobs];
}

/**
 * Generate image (standalone function).
 */
NSDictionary* UNImage(NSString* prompt, NSDictionary* options) {
    UNClient* client = [[UNClient alloc] init];
    return [client image:prompt options:options];
}

/**
 * Get supported languages (standalone function).
 * Results are cached for 1 hour in ~/.unsandbox/languages.json
 */
NSDictionary* UNLanguages(void) {
    UNClient* client = [[UNClient alloc] init];
    return [client languages];
}

// ============================================================================
// CLI Helper Functions
// ============================================================================

// ============================================================================
// Sudo OTP Challenge Handling
// ============================================================================

/**
 * Handle 428 sudo OTP challenge - prompts user for OTP and retries the request.
 *
 * @param responseData The JSON response containing challenge_id
 * @param meth HTTP method (DELETE, POST, etc.)
 * @param endpoint API endpoint path
 * @param body Request body (or nil for DELETE)
 * @param publicKey API public key
 * @param secretKey API secret key
 * @return YES on success, NO on failure
 */
BOOL handleSudoChallenge(NSDictionary* responseData, NSString* meth, NSString* endpoint, NSString* body, NSString* publicKey, NSString* secretKey) {
    NSString* challengeId = responseData[@"challenge_id"];

    fprintf(stderr, "%sConfirmation required. Check your email for a one-time code.%s\n",
            [YELLOW UTF8String], [RESET UTF8String]);
    fprintf(stderr, "Enter OTP: ");

    char otpBuffer[64];
    if (!fgets(otpBuffer, sizeof(otpBuffer), stdin)) {
        fprintf(stderr, "%sError: Failed to read OTP%s\n", [RED UTF8String], [RESET UTF8String]);
        return NO;
    }

    // Strip newline
    NSString* otp = [[NSString stringWithUTF8String:otpBuffer] stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceAndNewlineCharacterSet]];

    if ([otp length] == 0) {
        fprintf(stderr, "%sError: Operation cancelled%s\n", [RED UTF8String], [RESET UTF8String]);
        return NO;
    }

    // Build retry request with sudo headers
    NSString* urlString = [UN_API_BASE stringByAppendingString:endpoint];
    NSURL* url = [NSURL URLWithString:urlString];
    NSMutableURLRequest* request = [NSMutableURLRequest requestWithURL:url];
    [request setHTTPMethod:meth];
    [request setTimeoutInterval:UN_DEFAULT_TIMEOUT];

    NSString* bodyString = body ?: @"";
    if (body && [body length] > 0) {
        [request setHTTPBody:[body dataUsingEncoding:NSUTF8StringEncoding]];
    }

    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    NSString* signature = UNComputeSignature(secretKey, timestamp, meth, endpoint, bodyString);

    [request setValue:[@"Bearer " stringByAppendingString:publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:signature forHTTPHeaderField:@"X-Signature"];
    [request setValue:@"application/json" forHTTPHeaderField:@"Content-Type"];
    [request setValue:otp forHTTPHeaderField:@"X-Sudo-OTP"];
    if (challengeId) {
        [request setValue:challengeId forHTTPHeaderField:@"X-Sudo-Challenge"];
    }

    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* responseData2 = UNSendSynchronousRequest(request, &response, &error);

    if (error || [response statusCode] < 200 || [response statusCode] >= 300) {
        if (UNPrintErrorHint([response statusCode], UNParseErrorBody(responseData2),
                             UNRetryAfterHeader(response))) {
            return NO;
        }
        fprintf(stderr, "%sError: HTTP %ld%s\n",
                [RED UTF8String], (long)[response statusCode], [RESET UTF8String]);
        if (responseData2) {
            NSString* errMsg = [[NSString alloc] initWithData:responseData2 encoding:NSUTF8StringEncoding];
            fprintf(stderr, "%s\n", [errMsg UTF8String]);
        }
        return NO;
    }

    fprintf(stderr, "%sOperation completed successfully%s\n", [GREEN UTF8String], [RESET UTF8String]);
    return YES;
}

/**
 * Make an API request that returns status code and response (for 428 handling).
 */
NSDictionary* apiRequestWithStatusCLI(NSString* endpoint, NSString* method, NSDictionary* data, NSString* publicKey, NSString* secretKey, NSInteger* outStatusCode) {
    NSString* urlString = [UN_API_BASE stringByAppendingString:endpoint];
    NSURL* url = [NSURL URLWithString:urlString];
    NSMutableURLRequest* request = [NSMutableURLRequest requestWithURL:url];
    [request setHTTPMethod:method];
    [request setTimeoutInterval:UN_DEFAULT_TIMEOUT];

    NSString* bodyString = @"";
    if (data) {
        NSError* error = nil;
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:data options:0 error:&error];
        if (error) {
            *outStatusCode = 500;
            return @{@"error": [error localizedDescription]};
        }
        bodyString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        [request setHTTPBody:jsonData];
    }

    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    NSString* signature = UNComputeSignature(secretKey, timestamp, method, endpoint, bodyString);

    [request setValue:[@"Bearer " stringByAppendingString:publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:signature forHTTPHeaderField:@"X-Signature"];
    [request setValue:@"application/json" forHTTPHeaderField:@"Content-Type"];

    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* responseData = UNSendSynchronousRequest(request, &response, &error);

    *outStatusCode = [response statusCode];

    if (error) {
        return @{@"error": [error localizedDescription]};
    }

    id parsed = responseData ? [NSJSONSerialization JSONObjectWithData:responseData options:0 error:nil] : nil;
    NSDictionary* result = [parsed isKindOfClass:[NSDictionary class]] ? parsed : @{};
    // Fold a numeric Retry-After header into the body so callers read one field
    NSString* retryHeader = UNRetryAfterHeader(response);
    NSInteger retry = UNExtractRetryAfter(retryHeader, nil);
    // HTTP Retry-After header always wins over a body retry_after_s
    if (retry >= 0) {
        NSMutableDictionary* m = [result mutableCopy];
        m[@"retry_after_s"] = @(retry);
        result = m;
    }
    return result;
}

NSDictionary* apiRequestCLI(NSString* endpoint, NSString* method, NSDictionary* data, NSString* publicKey, NSString* secretKey) {
    NSString* urlString = [UN_API_BASE stringByAppendingString:endpoint];
    NSURL* url = [NSURL URLWithString:urlString];
    NSMutableURLRequest* request = [NSMutableURLRequest requestWithURL:url];
    [request setHTTPMethod:method];
    [request setTimeoutInterval:UN_DEFAULT_TIMEOUT];

    NSString* bodyString = @"";
    if (data) {
        NSError* error = nil;
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:data options:0 error:&error];
        if (error) {
            fprintf(stderr, "%sError creating JSON: %s%s\n",
                    [RED UTF8String], [[error localizedDescription] UTF8String], [RESET UTF8String]);
            exit(1);
        }
        bodyString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        [request setHTTPBody:jsonData];
    }

    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    NSString* signature = UNComputeSignature(secretKey, timestamp, method, endpoint, bodyString);

    [request setValue:[@"Bearer " stringByAppendingString:publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:signature forHTTPHeaderField:@"X-Signature"];
    [request setValue:@"application/json" forHTTPHeaderField:@"Content-Type"];

    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* responseData = UNSendSynchronousRequest(request, &response, &error);

    if (error || ([response statusCode] != 200 && [response statusCode] != 201)) {
        if (UNPrintErrorHint([response statusCode], UNParseErrorBody(responseData),
                             UNRetryAfterHeader(response))) {
            exit(1);
        }
        fprintf(stderr, "%sError: HTTP %ld%s\n",
                [RED UTF8String], (long)[response statusCode], [RESET UTF8String]);
        if (responseData) {
            NSString* errMsg = [[NSString alloc] initWithData:responseData encoding:NSUTF8StringEncoding];
            fprintf(stderr, "%s\n", [errMsg UTF8String]);
            UNCheckClockDrift(errMsg);
        }
        exit(1);
    }

    NSDictionary* result = [NSJSONSerialization JSONObjectWithData:responseData options:0 error:&error];
    if (error) {
        fprintf(stderr, "%sError parsing JSON: %s%s\n",
                [RED UTF8String], [[error localizedDescription] UTF8String], [RESET UTF8String]);
        exit(1);
    }

    return result;
}

NSDictionary* apiRequestPutTextCLI(NSString* endpoint, NSString* content, NSString* publicKey, NSString* secretKey) {
    NSString* urlString = [UN_API_BASE stringByAppendingString:endpoint];
    NSURL* url = [NSURL URLWithString:urlString];
    NSMutableURLRequest* request = [NSMutableURLRequest requestWithURL:url];
    [request setHTTPMethod:@"PUT"];
    [request setTimeoutInterval:UN_DEFAULT_TIMEOUT];
    [request setHTTPBody:[content dataUsingEncoding:NSUTF8StringEncoding]];

    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    NSString* signature = UNComputeSignature(secretKey, timestamp, @"PUT", endpoint, content);

    [request setValue:[@"Bearer " stringByAppendingString:publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:signature forHTTPHeaderField:@"X-Signature"];
    [request setValue:@"text/plain" forHTTPHeaderField:@"Content-Type"];

    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* responseData = UNSendSynchronousRequest(request, &response, &error);

    if (error || ([response statusCode] != 200 && [response statusCode] != 201)) {
        if (UNPrintErrorHint([response statusCode], UNParseErrorBody(responseData),
                             UNRetryAfterHeader(response))) {
            exit(1);
        }
        fprintf(stderr, "%sError: HTTP %ld%s\n",
                [RED UTF8String], (long)[response statusCode], [RESET UTF8String]);
        if (responseData) {
            NSString* errMsg = [[NSString alloc] initWithData:responseData encoding:NSUTF8StringEncoding];
            fprintf(stderr, "%s\n", [errMsg UTF8String]);
        }
        exit(1);
    }

    NSDictionary* result = [NSJSONSerialization JSONObjectWithData:responseData options:0 error:&error];
    return result;
}

NSString* buildEnvContent(NSArray* envVars, NSString* envFile) {
    NSMutableArray* lines = [NSMutableArray array];
    for (NSString* var in envVars) {
        [lines addObject:var];
    }
    if (envFile && [[NSFileManager defaultManager] fileExistsAtPath:envFile]) {
        NSString* fileContent = [NSString stringWithContentsOfFile:envFile encoding:NSUTF8StringEncoding error:nil];
        for (NSString* line in [fileContent componentsSeparatedByString:@"\n"]) {
            NSString* trimmed = [line stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceCharacterSet]];
            if ([trimmed length] == 0 || [trimmed hasPrefix:@"#"]) continue;
            [lines addObject:line];
        }
    }
    return [lines componentsJoinedByString:@"\n"];
}

// Service vault functions
void serviceEnvStatus(NSString* serviceId, NSString* publicKey, NSString* secretKey) {
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/env", serviceId];
    NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
    NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
    NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
    printf("%s\n", [jsonString UTF8String]);
}

void serviceEnvSet(NSString* serviceId, NSString* content, NSString* publicKey, NSString* secretKey) {
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/env", serviceId];
    NSDictionary* result = apiRequestPutTextCLI(endpoint, content, publicKey, secretKey);
    NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
    NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
    printf("%s\n", [jsonString UTF8String]);
}

void serviceEnvExport(NSString* serviceId, NSString* publicKey, NSString* secretKey) {
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/env/export", serviceId];
    NSDictionary* result = apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
    if (result[@"content"]) {
        printf("%s", [result[@"content"] UTF8String]);
    }
}

void serviceEnvDelete(NSString* serviceId, NSString* publicKey, NSString* secretKey) {
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/env", serviceId];
    apiRequestCLI(endpoint, @"DELETE", nil, publicKey, secretKey);
    printf("%sVault deleted for: %s%s\n", [GREEN UTF8String], [serviceId UTF8String], [RESET UTF8String]);
}

// ============================================================================
// CLI Commands
// ============================================================================

void cmdExecute(NSArray* args) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);
    NSString* sourceFile = nil;
    NSMutableDictionary* envVars = [NSMutableDictionary dictionary];
    NSMutableArray* inputFiles = [NSMutableArray array];
    BOOL artifacts = NO;
    NSString* outputDir = @".";
    NSString* network = nil;
    int vcpu = 0;

    for (NSUInteger i = 0; i < [args count]; i++) {
        NSString* arg = args[i];
        if ([arg isEqualToString:@"-e"] && i + 1 < [args count]) {
            NSArray* parts = [args[++i] componentsSeparatedByString:@"="];
            if ([parts count] >= 2) {
                envVars[parts[0]] = [[parts subarrayWithRange:NSMakeRange(1, [parts count] - 1)] componentsJoinedByString:@"="];
            }
        } else if ([arg isEqualToString:@"-f"] && i + 1 < [args count]) {
            [inputFiles addObject:args[++i]];
        } else if ([arg isEqualToString:@"-a"]) {
            artifacts = YES;
        } else if ([arg isEqualToString:@"-o"] && i + 1 < [args count]) {
            outputDir = args[++i];
        } else if ([arg isEqualToString:@"-n"] && i + 1 < [args count]) {
            network = args[++i];
        } else if ([arg isEqualToString:@"-v"] && i + 1 < [args count]) {
            vcpu = [args[++i] intValue];
        } else if (![arg hasPrefix:@"-"]) {
            sourceFile = arg;
        }
    }

    if (!sourceFile) {
        fprintf(stderr, "Usage: un.m [options] <source_file>\n");
        exit(1);
    }

    NSFileManager* fm = [NSFileManager defaultManager];
    if (![fm fileExistsAtPath:sourceFile]) {
        fprintf(stderr, "%sError: File not found: %s%s\n",
                [RED UTF8String], [sourceFile UTF8String], [RESET UTF8String]);
        exit(1);
    }

    NSError* error = nil;
    NSString* code = [NSString stringWithContentsOfFile:sourceFile encoding:NSUTF8StringEncoding error:&error];
    if (error) {
        fprintf(stderr, "%sError reading file: %s%s\n",
                [RED UTF8String], [[error localizedDescription] UTF8String], [RESET UTF8String]);
        exit(1);
    }

    NSString* language = UNDetectLanguage(sourceFile);
    if (!language) {
        fprintf(stderr, "%sError: Cannot detect language for %s%s\n",
                [RED UTF8String], [sourceFile UTF8String], [RESET UTF8String]);
        exit(1);
    }

    NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:@{
        @"language": language,
        @"code": code
    }];

    if ([envVars count] > 0) {
        payload[@"env"] = envVars;
    }

    if ([inputFiles count] > 0) {
        NSMutableArray* files = [NSMutableArray array];
        for (NSString* filepath in inputFiles) {
            if (![fm fileExistsAtPath:filepath]) {
                fprintf(stderr, "%sError: Input file not found: %s%s\n",
                        [RED UTF8String], [filepath UTF8String], [RESET UTF8String]);
                exit(1);
            }
            NSData* content = [NSData dataWithContentsOfFile:filepath];
            NSString* b64Content = [content base64EncodedStringWithOptions:0];
            [files addObject:@{
                @"filename": [filepath lastPathComponent],
                @"content_base64": b64Content
            }];
        }
        payload[@"input_files"] = files;
    }

    if (artifacts) payload[@"return_artifacts"] = @YES;
    if (network) payload[@"network"] = network;
    if (g_targetOS) payload[@"os"] = g_targetOS;
    if (vcpu > 0) payload[@"vcpu"] = @(vcpu);

    NSDictionary* result = apiRequestCLI(@"/execute", @"POST", payload, publicKey, secretKey);

    NSString* stdoutText = result[@"stdout"] ?: @"";
    NSString* stderrText = result[@"stderr"] ?: @"";

    if ([stdoutText length] > 0) {
        printf("%s%s%s", [BLUE UTF8String], [stdoutText UTF8String], [RESET UTF8String]);
    }
    if ([stderrText length] > 0) {
        fprintf(stderr, "%s%s%s", [RED UTF8String], [stderrText UTF8String], [RESET UTF8String]);
    }

    if (artifacts && result[@"artifacts"]) {
        [fm createDirectoryAtPath:outputDir withIntermediateDirectories:YES attributes:nil error:nil];
        for (NSDictionary* artifact in result[@"artifacts"]) {
            NSString* filename = artifact[@"filename"];
            NSString* b64Content = artifact[@"content_base64"];
            NSData* content = [[NSData alloc] initWithBase64EncodedString:b64Content options:0];
            NSString* path = [outputDir stringByAppendingPathComponent:filename];
            [content writeToFile:path atomically:YES];
            [fm setAttributes:@{NSFilePosixPermissions: @0755} ofItemAtPath:path error:nil];
            fprintf(stderr, "%sSaved: %s%s\n", [GREEN UTF8String], [path UTF8String], [RESET UTF8String]);
        }
    }

    int exitCode = [result[@"exit_code"] intValue];
    exit(exitCode);
}

void cmdSession(NSArray* args) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);
    BOOL listMode = NO;
    NSString* killId = nil;
    NSString* shell = nil;
    NSString* network = nil;
    int vcpu = 0;
    NSMutableArray* inputFiles = [NSMutableArray array];

    for (NSUInteger i = 0; i < [args count]; i++) {
        NSString* arg = args[i];
        if ([arg isEqualToString:@"--list"]) {
            listMode = YES;
        } else if ([arg isEqualToString:@"--kill"] && i + 1 < [args count]) {
            killId = args[++i];
        } else if ([arg isEqualToString:@"--shell"] && i + 1 < [args count]) {
            shell = args[++i];
        } else if ([arg isEqualToString:@"-f"] && i + 1 < [args count]) {
            [inputFiles addObject:args[++i]];
        } else if ([arg isEqualToString:@"-n"] && i + 1 < [args count]) {
            network = args[++i];
        } else if ([arg isEqualToString:@"-v"] && i + 1 < [args count]) {
            vcpu = [args[++i] intValue];
        }
    }

    if (listMode) {
        NSDictionary* result = apiRequestCLI(@"/sessions", @"GET", nil, publicKey, secretKey);
        NSArray* sessions = result[@"sessions"];
        if ([sessions count] == 0) {
            printf("No active sessions\n");
        } else {
            printf("%-40s %-10s %-10s %s\n", "ID", "Shell", "Status", "Created");
            for (NSDictionary* s in sessions) {
                printf("%-40s %-10s %-10s %s\n",
                       [s[@"id"] UTF8String],
                       [s[@"shell"] UTF8String],
                       [s[@"status"] UTF8String],
                       [s[@"created_at"] UTF8String]);
            }
        }
        return;
    }

    if (killId) {
        NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@", killId];
        apiRequestCLI(endpoint, @"DELETE", nil, publicKey, secretKey);
        printf("%sSession terminated: %s%s\n", [GREEN UTF8String], [killId UTF8String], [RESET UTF8String]);
        return;
    }

    NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:@{
        @"shell": shell ?: @"bash"
    }];
    if (network) payload[@"network"] = network;
    if (g_targetOS) payload[@"os"] = g_targetOS;
    if (vcpu > 0) payload[@"vcpu"] = @(vcpu);

    if ([inputFiles count] > 0) {
        NSFileManager* fm = [NSFileManager defaultManager];
        NSMutableArray* files = [NSMutableArray array];
        for (NSString* filepath in inputFiles) {
            if (![fm fileExistsAtPath:filepath]) {
                fprintf(stderr, "%sError: Input file not found: %s%s\n",
                        [RED UTF8String], [filepath UTF8String], [RESET UTF8String]);
                exit(1);
            }
            NSData* content = [NSData dataWithContentsOfFile:filepath];
            NSString* b64Content = [content base64EncodedStringWithOptions:0];
            [files addObject:@{
                @"filename": [filepath lastPathComponent],
                @"content_base64": b64Content
            }];
        }
        payload[@"input_files"] = files;
    }

    printf("%sCreating session...%s\n", [YELLOW UTF8String], [RESET UTF8String]);
    NSDictionary* result = apiRequestCLI(@"/sessions", @"POST", payload, publicKey, secretKey);
    printf("%sSession created: %s%s\n", [GREEN UTF8String], [result[@"id"] UTF8String], [RESET UTF8String]);
    printf("%s(Interactive sessions require WebSocket - use un2 for full support)%s\n",
           [YELLOW UTF8String], [RESET UTF8String]);
}

/**
 * Set unfreeze_on_demand flag for a service.
 */
void setServiceUnfreezeOnDemand(NSString* serviceId, BOOL enabled, NSString* publicKey, NSString* secretKey) {
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@", serviceId];
    NSDictionary* payload = @{@"unfreeze_on_demand": @(enabled)};
    apiRequestCLI(endpoint, @"PATCH", payload, publicKey, secretKey);
}

void cmdService(NSArray* args) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);
    BOOL listMode = NO;
    NSString* infoId = nil;
    NSString* logsId = nil;
    NSString* sleepId = nil;
    NSString* wakeId = nil;
    NSString* destroyId = nil;
    NSString* name = nil;
    NSString* ports = nil;
    NSString* type = nil;
    NSString* bootstrap = nil;
    NSString* bootstrapFile = nil;
    NSString* network = nil;
    int vcpu = 0;
    BOOL unfreezeOnDemand = NO;
    NSString* setUnfreezeOnDemandId = nil;
    BOOL setUnfreezeOnDemandEnabled = NO;
    NSMutableArray* inputFiles = [NSMutableArray array];
    NSMutableArray* envVars = [NSMutableArray array];
    NSString* envFile = nil;

    // Check for 'env' subcommand first
    if ([args count] >= 1 && [args[0] isEqualToString:@"env"]) {
        if ([args count] < 3) {
            fprintf(stderr, "Usage: un.m service env <status|set|export|delete> <service_id> [options]\n");
            exit(1);
        }
        NSString* envAction = args[1];
        NSString* envTarget = args[2];

        for (NSUInteger i = 3; i < [args count]; i++) {
            NSString* arg = args[i];
            if ([arg isEqualToString:@"-e"] && i + 1 < [args count]) {
                [envVars addObject:args[++i]];
            } else if ([arg isEqualToString:@"--env-file"] && i + 1 < [args count]) {
                envFile = args[++i];
            }
        }

        if ([envAction isEqualToString:@"status"]) {
            serviceEnvStatus(envTarget, publicKey, secretKey);
        } else if ([envAction isEqualToString:@"set"]) {
            NSString* content = buildEnvContent(envVars, envFile);
            if ([content length] == 0) {
                fprintf(stderr, "%sError: No environment variables to set%s\n", [RED UTF8String], [RESET UTF8String]);
                exit(1);
            }
            serviceEnvSet(envTarget, content, publicKey, secretKey);
        } else if ([envAction isEqualToString:@"export"]) {
            serviceEnvExport(envTarget, publicKey, secretKey);
        } else if ([envAction isEqualToString:@"delete"]) {
            serviceEnvDelete(envTarget, publicKey, secretKey);
        } else {
            fprintf(stderr, "%sError: Unknown env action '%s'. Use status, set, export, or delete%s\n",
                    [RED UTF8String], [envAction UTF8String], [RESET UTF8String]);
            exit(1);
        }
        return;
    }

    for (NSUInteger i = 0; i < [args count]; i++) {
        NSString* arg = args[i];
        if ([arg isEqualToString:@"--list"]) {
            listMode = YES;
        } else if ([arg isEqualToString:@"--info"] && i + 1 < [args count]) {
            infoId = args[++i];
        } else if ([arg isEqualToString:@"--logs"] && i + 1 < [args count]) {
            logsId = args[++i];
        } else if ([arg isEqualToString:@"--freeze"] && i + 1 < [args count]) {
            sleepId = args[++i];
        } else if ([arg isEqualToString:@"--unfreeze"] && i + 1 < [args count]) {
            wakeId = args[++i];
        } else if ([arg isEqualToString:@"--destroy"] && i + 1 < [args count]) {
            destroyId = args[++i];
        } else if ([arg isEqualToString:@"--name"] && i + 1 < [args count]) {
            name = args[++i];
        } else if ([arg isEqualToString:@"--ports"] && i + 1 < [args count]) {
            ports = args[++i];
        } else if ([arg isEqualToString:@"--type"] && i + 1 < [args count]) {
            type = args[++i];
        } else if ([arg isEqualToString:@"--bootstrap"] && i + 1 < [args count]) {
            bootstrap = args[++i];
        } else if ([arg isEqualToString:@"--bootstrap-file"] && i + 1 < [args count]) {
            bootstrapFile = args[++i];
        } else if ([arg isEqualToString:@"-f"] && i + 1 < [args count]) {
            [inputFiles addObject:args[++i]];
        } else if ([arg isEqualToString:@"-e"] && i + 1 < [args count]) {
            [envVars addObject:args[++i]];
        } else if ([arg isEqualToString:@"--env-file"] && i + 1 < [args count]) {
            envFile = args[++i];
        } else if ([arg isEqualToString:@"-n"] && i + 1 < [args count]) {
            network = args[++i];
        } else if ([arg isEqualToString:@"-v"] && i + 1 < [args count]) {
            vcpu = [args[++i] intValue];
        } else if ([arg isEqualToString:@"--unfreeze-on-demand"]) {
            unfreezeOnDemand = YES;
        } else if ([arg isEqualToString:@"--set-unfreeze-on-demand"] && i + 2 < [args count]) {
            setUnfreezeOnDemandId = args[++i];
            NSString* enabledStr = args[++i];
            setUnfreezeOnDemandEnabled = [enabledStr isEqualToString:@"true"] || [enabledStr isEqualToString:@"1"];
        }
    }

    if (setUnfreezeOnDemandId) {
        setServiceUnfreezeOnDemand(setUnfreezeOnDemandId, setUnfreezeOnDemandEnabled, publicKey, secretKey);
        NSString* status = setUnfreezeOnDemandEnabled ? @"enabled" : @"disabled";
        printf("%sUnfreeze-on-demand %s for service: %s%s\n",
               [GREEN UTF8String], [status UTF8String], [setUnfreezeOnDemandId UTF8String], [RESET UTF8String]);
        return;
    }

    if (listMode) {
        NSDictionary* result = apiRequestCLI(@"/services", @"GET", nil, publicKey, secretKey);
        NSArray* services = result[@"services"];
        if ([services count] == 0) {
            printf("No services\n");
        } else {
            printf("%-20s %-15s %-10s %-15s %s\n", "ID", "Name", "Status", "Ports", "Domains");
            for (NSDictionary* s in services) {
                NSArray* portArray = s[@"ports"];
                NSArray* domainArray = s[@"domains"];
                NSString* portStr = [portArray componentsJoinedByString:@","];
                NSString* domainStr = [domainArray componentsJoinedByString:@","];
                printf("%-20s %-15s %-10s %-15s %s\n",
                       [s[@"id"] UTF8String],
                       [s[@"name"] UTF8String],
                       [s[@"status"] UTF8String],
                       [portStr UTF8String],
                       [domainStr UTF8String]);
            }
        }
        return;
    }

    if (infoId) {
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@", infoId];
        NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (logsId) {
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/logs", logsId];
        NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
        printf("%s", [result[@"logs"] UTF8String]);
        return;
    }

    if (sleepId) {
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/freeze", sleepId];
        apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
        printf("%sService frozen: %s%s\n", [GREEN UTF8String], [sleepId UTF8String], [RESET UTF8String]);
        return;
    }

    if (wakeId) {
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/unfreeze", wakeId];
        apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
        printf("%sService unfreezing: %s%s\n", [GREEN UTF8String], [wakeId UTF8String], [RESET UTF8String]);
        return;
    }

    if (destroyId) {
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@", destroyId];
        NSInteger statusCode = 0;
        NSDictionary* response = apiRequestWithStatusCLI(endpoint, @"DELETE", nil, publicKey, secretKey, &statusCode);

        if (statusCode == 428) {
            if (handleSudoChallenge(response, @"DELETE", endpoint, nil, publicKey, secretKey)) {
                printf("%sService destroyed: %s%s\n", [GREEN UTF8String], [destroyId UTF8String], [RESET UTF8String]);
            } else {
                exit(1);
            }
        } else if (statusCode >= 200 && statusCode < 300) {
            printf("%sService destroyed: %s%s\n", [GREEN UTF8String], [destroyId UTF8String], [RESET UTF8String]);
        } else {
            if (!UNPrintErrorHint(statusCode, response, nil)) {
                fprintf(stderr, "%sError: HTTP %ld%s\n", [RED UTF8String], (long)statusCode, [RESET UTF8String]);
            }
            exit(1);
        }
        return;
    }

    if (name) {
        NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:@{@"name": name}];

        if (ports) {
            NSArray* portStrings = [ports componentsSeparatedByString:@","];
            NSMutableArray* portNumbers = [NSMutableArray array];
            for (NSString* p in portStrings) {
                [portNumbers addObject:@([p intValue])];
            }
            payload[@"ports"] = portNumbers;
        }

        if (type) payload[@"service_type"] = type;
        if (bootstrap) payload[@"bootstrap"] = bootstrap;

        if (bootstrapFile) {
            NSFileManager* fm = [NSFileManager defaultManager];
            if ([fm fileExistsAtPath:bootstrapFile]) {
                NSString* content = [NSString stringWithContentsOfFile:bootstrapFile encoding:NSUTF8StringEncoding error:nil];
                payload[@"bootstrap_content"] = content;
            } else {
                fprintf(stderr, "%sError: Bootstrap file not found: %s%s\n",
                        [RED UTF8String], [bootstrapFile UTF8String], [RESET UTF8String]);
                exit(1);
            }
        }

        if ([inputFiles count] > 0) {
            NSFileManager* fm = [NSFileManager defaultManager];
            NSMutableArray* files = [NSMutableArray array];
            for (NSString* filepath in inputFiles) {
                if (![fm fileExistsAtPath:filepath]) {
                    fprintf(stderr, "%sError: Input file not found: %s%s\n",
                            [RED UTF8String], [filepath UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                NSData* content = [NSData dataWithContentsOfFile:filepath];
                NSString* b64Content = [content base64EncodedStringWithOptions:0];
                [files addObject:@{
                    @"filename": [filepath lastPathComponent],
                    @"content_base64": b64Content
                }];
            }
            payload[@"input_files"] = files;
        }

        if (network) payload[@"network"] = network;
        if (g_targetOS) payload[@"os"] = g_targetOS;
        if (vcpu > 0) payload[@"vcpu"] = @(vcpu);
        if (unfreezeOnDemand) payload[@"unfreeze_on_demand"] = @YES;

        NSDictionary* result = apiRequestCLI(@"/services", @"POST", payload, publicKey, secretKey);
        printf("%sService created: %s%s\n", [GREEN UTF8String], [result[@"id"] UTF8String], [RESET UTF8String]);
        printf("Name: %s\n", [result[@"name"] UTF8String]);
        if (result[@"url"]) {
            printf("URL: %s\n", [result[@"url"] UTF8String]);
        }

        NSString* envContent = buildEnvContent(envVars, envFile);
        if ([envContent length] > 0 && result[@"id"]) {
            printf("%sSetting vault for service...%s\n", [YELLOW UTF8String], [RESET UTF8String]);
            serviceEnvSet(result[@"id"], envContent, publicKey, secretKey);
        }
        return;
    }

    fprintf(stderr, "%sError: Specify --name to create a service, or use --list, --info, env, etc.%s\n",
            [RED UTF8String], [RESET UTF8String]);
    exit(1);
}

/**
 * The accounts.csv the CLI's credentials came from, or nil (environment variables).
 * Mirrors UNGetCredentials' tiers.
 */
NSString* UNCredentialsCsvPath(void) {
    NSDictionary* env = [[NSProcessInfo processInfo] environment];
    NSInteger index = g_accountIndex;
    if (index < 0) {
        if ([env[@"UNSANDBOX_PUBLIC_KEY"] length] > 0 && [env[@"UNSANDBOX_SECRET_KEY"] length] > 0) return nil;
        if ([env[@"UNSANDBOX_API_KEY"] length] > 0) return nil;
        index = env[@"UNSANDBOX_ACCOUNT"] ? [env[@"UNSANDBOX_ACCOUNT"] integerValue] : 0;
    }
    NSString* homeCsv = [UNHomeDirectory() stringByAppendingPathComponent:@".unsandbox/accounts.csv"];
    for (NSString* path in @[homeCsv, @"accounts.csv"]) {
        NSString* pk = nil, *sk = nil;
        UNLoadCredentialsFromCSV(path, index, &pk, &sk);
        if ([pk length] > 0) return path;
    }
    return nil;
}

/**
 * Replace the secret (2nd field) on the line whose 1st field is publicKey. Every other
 * line, field, comment and the order stay as they are. Temp file (0600) + rename.
 */
BOOL UNRewriteAccountsCsv(NSString* path, NSString* publicKey, NSString* newSecret) {
    NSString* content = [NSString stringWithContentsOfFile:path encoding:NSUTF8StringEncoding error:nil];
    if (!content) return NO;
    NSMutableArray* lines = [[content componentsSeparatedByString:@"\n"] mutableCopy];
    BOOL changed = NO;
    for (NSUInteger i = 0; i < [lines count]; i++) {
        NSString* trimmed = [lines[i] stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceAndNewlineCharacterSet]];
        if ([trimmed length] == 0 || [trimmed hasPrefix:@"#"]) continue;
        NSMutableArray* fields = [[lines[i] componentsSeparatedByString:@","] mutableCopy];
        if ([fields count] >= 2 &&
            [[fields[0] stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceCharacterSet]] isEqualToString:publicKey]) {
            fields[1] = newSecret;
            lines[i] = [fields componentsJoinedByString:@","];
            changed = YES;
            break;
        }
    }
    if (!changed) return NO;

    NSString* dir = [path stringByDeletingLastPathComponent];
    if ([dir length] == 0) dir = @".";
    NSString* tmpl = [dir stringByAppendingPathComponent:@".accounts.csv.XXXXXX"];
    char tmpPath[4096];
    strncpy(tmpPath, [tmpl fileSystemRepresentation], sizeof(tmpPath) - 1);
    tmpPath[sizeof(tmpPath) - 1] = 0;
    int fd = mkstemp(tmpPath);  // created 0600
    if (fd < 0) return NO;
    fchmod(fd, 0600);
    NSData* data = [[lines componentsJoinedByString:@"\n"] dataUsingEncoding:NSUTF8StringEncoding];
    const char* bytes = [data bytes];
    size_t left = [data length];
    while (left > 0) {
        ssize_t n = write(fd, bytes, left);
        if (n <= 0) { close(fd); unlink(tmpPath); return NO; }
        bytes += n; left -= (size_t)n;
    }
    if (fsync(fd) != 0 || close(fd) != 0) { unlink(tmpPath); return NO; }
    if (rename(tmpPath, [path fileSystemRepresentation]) != 0) { unlink(tmpPath); return NO; }
    return YES;
}

/**
 * POST /keys/self/rotate-secret with body {} (HMAC-signed), optionally with sudo OTP headers.
 */
static NSDictionary* UNRotatePost(NSString* publicKey, NSString* secretKey, NSString* otp, NSString* challenge, NSInteger* outStatus, NSString** outRetryAfter) {
    NSString* path = @"/keys/self/rotate-secret";
    NSString* body = @"{}";
    NSMutableURLRequest* request = [NSMutableURLRequest requestWithURL:[NSURL URLWithString:[UN_API_BASE stringByAppendingString:path]]];
    [request setHTTPMethod:@"POST"];
    [request setTimeoutInterval:120];
    [request setHTTPBody:[body dataUsingEncoding:NSUTF8StringEncoding]];
    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    [request setValue:@"application/json" forHTTPHeaderField:@"Content-Type"];
    [request setValue:[@"Bearer " stringByAppendingString:publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:UNComputeSignature(secretKey, timestamp, @"POST", path, body) forHTTPHeaderField:@"X-Signature"];
    if ([otp length] > 0) {
        [request setValue:otp forHTTPHeaderField:@"X-Sudo-OTP"];
        [request setValue:(challenge ?: @"") forHTTPHeaderField:@"X-Sudo-Challenge"];
    }
    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* data = UNSendSynchronousRequest(request, &response, &error);
    *outStatus = response ? [response statusCode] : 0;
    if (*outStatus == 0) {
        fprintf(stderr, "Error: %s\n", [[error localizedDescription] ?: @"request failed" UTF8String]);
        exit(4);
    }
    if (outRetryAfter) *outRetryAfter = UNRetryAfterHeader(response);
    id json = data ? [NSJSONSerialization JSONObjectWithData:data options:0 error:nil] : nil;
    return [json isKindOfClass:[NSDictionary class]] ? json : @{};
}

/**
 * un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
 */
void cmdKeyRotate(NSString* publicKey, NSString* secretKey, NSString* otpArg) {
    NSString* dir = [UNHomeDirectory() stringByAppendingPathComponent:@".unsandbox"];
    const char* pk = [publicKey UTF8String];
    unsigned char digest[32];
    UN_SHA256(pk, strlen(pk), digest);
    NSMutableString* hex = [NSMutableString string];
    for (int i = 0; i < 8; i++) [hex appendFormat:@"%02x", digest[i]];
    NSString* challengeFile = [dir stringByAppendingPathComponent:[NSString stringWithFormat:@"rotate-%@.challenge", hex]];

    NSInteger status = 0;
    NSDictionary* resp = nil;
    NSString* retryAfter = nil;
    if (otpArg) {
        NSString* challenge = [NSString stringWithContentsOfFile:challengeFile encoding:NSUTF8StringEncoding error:nil];
        if (!challenge) {
            fprintf(stderr, "Error: no rotation in progress; run: un key --rotate\n");
            exit(2);
        }
        challenge = [challenge stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceAndNewlineCharacterSet]];
        NSString* otp = [otpArg stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceAndNewlineCharacterSet]];
        resp = UNRotatePost(publicKey, secretKey, otp, challenge, &status, &retryAfter);
        // Keep the challenge on 400/401/403/429/5xx so the user can retry; only
        // drop it on success or when the server says it is gone (404/410).
        if ((status >= 200 && status < 300) || status == 404 || status == 410) {
            unlink([challengeFile fileSystemRepresentation]);
        }
    } else {
        resp = UNRotatePost(publicKey, secretKey, nil, nil, &status, &retryAfter);
        if (status == 428) {
            NSString* challenge = [resp[@"challenge_id"] isKindOfClass:[NSString class]] ? resp[@"challenge_id"] : @"";
            if (isatty(STDIN_FILENO)) {
                fprintf(stderr, "One-time code emailed to the key owner.\n");
                fprintf(stderr, "Code: ");
                fflush(stderr);
                char buf[256];
                NSString* otp = fgets(buf, sizeof(buf), stdin) ? [[NSString stringWithUTF8String:buf]
                    stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceAndNewlineCharacterSet]] : @"";
                if ([otp length] == 0) {
                    fprintf(stderr, "Error: cancelled\n");
                    exit(1);
                }
                resp = UNRotatePost(publicKey, secretKey, otp, challenge, &status, &retryAfter);
            } else {
                mkdir([dir fileSystemRepresentation], 0700);
                int fd = open([challengeFile fileSystemRepresentation], O_WRONLY | O_CREAT | O_TRUNC, 0600);
                const char* c = [challenge UTF8String];
                if (fd < 0 || write(fd, c, strlen(c)) != (ssize_t)strlen(c) || fchmod(fd, 0600) != 0 || close(fd) != 0) {
                    fprintf(stderr, "Error: cannot save challenge to %s\n", [challengeFile UTF8String]);
                    exit(1);
                }
                printf("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE\n");
                return;
            }
        }
    }

    if (status != 200) {
        if (status == 403 && [resp[@"error"] isEqual:@"email_required"]) {
            fprintf(stderr, "Error: this key has no email; add one or use POST /keys/recover\n");
            exit(3);
        }
        if (status == 401) {
            fprintf(stderr, "Error: authentication failed\n");
            exit(3);
        }
        // 402 / credit-required 403 / 429: API message, top-up URL, retry hint
        if (UNPrintErrorHint(status, resp, retryAfter)) exit(4);
        id msg = resp[@"message"] ?: resp[@"error"];
        NSString* text = [msg isKindOfClass:[NSString class]] ? msg : [NSString stringWithFormat:@"HTTP %ld", (long)status];
        fprintf(stderr, "Error: %s\n", [text UTF8String]);
        exit(4);
    }
    NSString* newSecret = [resp[@"secret"] isKindOfClass:[NSString class]] ? resp[@"secret"] : nil;
    if ([newSecret length] == 0) {
        fprintf(stderr, "Error: API returned no secret\n");
        exit(4);
    }

    NSString* csvPath = UNCredentialsCsvPath();
    if (csvPath && UNRewriteAccountsCsv(csvPath, publicKey, newSecret)) {
        printf("Secret rotated. Updated %s (public key %s).\n", [csvPath UTF8String], [publicKey UTF8String]);
    } else {
        printf("New secret (shown once, store it now): %s\n", [newSecret UTF8String]);
        printf("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.\n");
    }
}

void cmdKey(NSArray* args) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);

    BOOL rotate = NO;
    BOOL buyCredit = NO;
    NSString* otp = nil;
    for (NSUInteger i = 0; i < [args count]; i++) {
        if ([args[i] isEqualToString:@"--buy-credit"]) {
            buyCredit = YES;
        } else if ([args[i] isEqualToString:@"--rotate"]) {
            rotate = YES;
        } else if ([args[i] isEqualToString:@"--otp"] && i + 1 < [args count]) {
            otp = args[++i];
        }
    }
    if (rotate) {
        cmdKeyRotate(publicKey, secretKey, otp);
        return;
    }
    if (buyCredit) {
        // Open our portal's buy credit page (CLI_SPEC.md "un key --buy-credit").
        NSString* url = [NSString stringWithFormat:@"%@/buy-credit?key=%@", UN_PORTAL_BASE, publicKey];
        printf("Opening buy credit page in browser...\n");
        printf("If browser doesn't open, visit: %s\n", [url UTF8String]);
        if ([url rangeOfString:@"'"].location == NSNotFound) {
#ifdef __APPLE__
            NSString* cmd = [NSString stringWithFormat:@"open '%@' >/dev/null 2>&1", url];
#else
            NSString* cmd = [NSString stringWithFormat:@"xdg-open '%@' >/dev/null 2>&1", url];
#endif
            if (system([cmd UTF8String]) != 0) { /* ignore */ }
        }
        return;
    }

    // POST /keys/validate, empty body, HMAC-signed in-process (CLI_SPEC.md "un key output").
    NSString* path = @"/keys/validate";
    NSMutableURLRequest* request = [NSMutableURLRequest requestWithURL:[NSURL URLWithString:[UN_API_BASE stringByAppendingString:path]]];
    [request setHTTPMethod:@"POST"];
    [request setTimeoutInterval:60];
    [request setHTTPBody:[NSData data]];
    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    [request setValue:@"application/json" forHTTPHeaderField:@"Content-Type"];
    [request setValue:[@"Bearer " stringByAppendingString:publicKey] forHTTPHeaderField:@"Authorization"];
    if ([secretKey length] > 0) {
        [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
        [request setValue:UNComputeSignature(secretKey, timestamp, @"POST", path, @"") forHTTPHeaderField:@"X-Signature"];
    }
    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* data = UNSendSynchronousRequest(request, &response, &error);
    NSInteger code = response ? [response statusCode] : 0;
    if (code == 0) {
        fprintf(stderr, "%sError: %s%s\n", [RED UTF8String], [[error localizedDescription] ?: @"request failed" UTF8String], [RESET UTF8String]);
        exit(1);
    }
    id parsed = data ? [NSJSONSerialization JSONObjectWithData:data options:0 error:nil] : nil;
    NSDictionary* result = [parsed isKindOfClass:[NSDictionary class]] ? parsed : @{};
    NSString* (^field)(NSString*) = ^NSString*(NSString* k) {
        id v = result[k];
        if (!v || v == [NSNull null]) return nil;
        if ([v isKindOfClass:[NSString class]]) return v;
        if ([v isKindOfClass:[NSNumber class]]) return [NSString stringWithFormat:@"%lld", [v longLongValue]];
        return nil;
    };

    NSString* state = nil;
    NSString* reason = nil;
    if (code == 200) {
        state = field(@"status");
        if (!state) state = [result[@"valid"] boolValue] ? @"active" : @"invalid";
        reason = [@"status " stringByAppendingString:state];
    } else if (code == 401) {
        reason = field(@"error") ?: @"unauthorized";
        if ([reason isEqualToString:@":expired"] || [reason isEqualToString:@"expired"]) state = @"expired";
        else if ([reason isEqualToString:@":suspended"] || [reason isEqualToString:@"suspended"]) state = @"suspended";
        else state = @"invalid";
    } else {
        if (!UNPrintErrorHint(code, result, UNRetryAfterHeader(response))) {
            NSString* msg = field(@"message") ?: field(@"error") ?: @"";
            fprintf(stderr, "%sError: HTTP %ld %s%s\n", [RED UTF8String], (long)code, [msg UTF8String], [RESET UTF8String]);
        }
        exit(4);
    }

    if ([state isEqualToString:@"expired"]) {
        printf("%sExpired%s\n", [RED UTF8String], [RESET UTF8String]);
        printf("Public Key: %s\n", [publicKey UTF8String]);
        printf("%sTo buy credit: Visit %s/buy-credit?key=%s%s\n", [YELLOW UTF8String], [UN_PORTAL_BASE UTF8String], [publicKey UTF8String], [RESET UTF8String]);
        exit(3);
    } else if ([state isEqualToString:@"suspended"]) {
        printf("%sSuspended%s\n", [RED UTF8String], [RESET UTF8String]);
        printf("Public Key: %s\n", [publicKey UTF8String]);
        exit(3);
    } else if (![state isEqualToString:@"active"]) {
        printf("%sInvalid%s\n", [RED UTF8String], [RESET UTF8String]);
        printf("Public Key: %s\n", [publicKey UTF8String]);
        printf("Reason: %s\n", [reason UTF8String]);
        exit(3);
    }

    NSString* expires = @"N/A";
    NSString* remaining = @"N/A";
    NSString* vt = field(@"valid_through");
    if (vt) {
        long long secs = [vt longLongValue] / 1000;
        time_t tt = (time_t)secs;
        struct tm tmv;
        gmtime_r(&tt, &tmv);
        char buf[32];
        strftime(buf, sizeof buf, "%Y-%m-%dT%H:%M:%SZ", &tmv);
        expires = [NSString stringWithUTF8String:buf];
        long long left = secs - (long long)time(NULL);
        remaining = left <= 0 ? @"expired"
            : [NSString stringWithFormat:@"%lldd %lldh %lldm", left / 86400, left % 86400 / 3600, left % 3600 / 60];
    }
    printf("%sValid%s\n", [GREEN UTF8String], [RESET UTF8String]);
    printf("Public Key: %s\n", [publicKey UTF8String]);
    // Billing (ticket #155): "billing" wins; else derive from deprecated "tier"
    // (-1 free, 0 demo, other credit). Tier itself is never printed.
    NSString* billing = field(@"billing");
    if ([billing length] == 0) {
        NSString* tier = [result[@"tier"] isKindOfClass:[NSNumber class]] ? field(@"tier") : nil;
        if (!tier) billing = @"N/A";
        else if ([tier isEqualToString:@"-1"]) billing = @"free";
        else if ([tier isEqualToString:@"0"]) billing = @"demo";
        else billing = @"credit";
    }
    printf("Billing: %s\n", [billing UTF8String]);
    printf("Concurrency: %s\n", [(field(@"concurrency") ?: @"N/A") UTF8String]);
    NSString* creditUsd = [billing isEqualToString:@"credit"] && [result[@"credit_balance_usd"] isKindOfClass:[NSString class]]
        ? result[@"credit_balance_usd"] : nil;
    if (creditUsd) printf("Credit: $%s\n", [creditUsd UTF8String]);
    printf("Status: %s\n", [(field(@"status") ?: @"N/A") UTF8String]);
    printf("Expires: %s\n", [expires UTF8String]);
    printf("Time Remaining: %s\n", [remaining UTF8String]);
}

void cmdImage(NSArray* args) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);

    BOOL listMode = NO;
    NSString* infoId = nil;
    NSString* deleteId = nil;
    NSString* lockId = nil;
    NSString* unlockId = nil;
    NSString* publishId = nil;
    NSString* sourceType = nil;
    NSString* visibilityId = nil;
    NSString* visibilityMode = nil;
    NSString* spawnId = nil;
    NSString* cloneId = nil;
    NSString* name = nil;
    NSString* ports = nil;
    NSString* grantId = nil;
    NSString* revokeId = nil;
    NSString* trustedId = nil;
    NSString* trustedKey = nil;
    NSString* transferId = nil;
    NSString* toKey = nil;

    for (NSUInteger i = 0; i < [args count]; i++) {
        NSString* arg = args[i];
        if ([arg isEqualToString:@"--list"] || [arg isEqualToString:@"-l"]) {
            listMode = YES;
        } else if ([arg isEqualToString:@"--info"] && i + 1 < [args count]) {
            infoId = args[++i];
        } else if ([arg isEqualToString:@"--delete"] && i + 1 < [args count]) {
            deleteId = args[++i];
        } else if ([arg isEqualToString:@"--lock"] && i + 1 < [args count]) {
            lockId = args[++i];
        } else if ([arg isEqualToString:@"--unlock"] && i + 1 < [args count]) {
            unlockId = args[++i];
        } else if ([arg isEqualToString:@"--publish"] && i + 1 < [args count]) {
            publishId = args[++i];
        } else if ([arg isEqualToString:@"--source-type"] && i + 1 < [args count]) {
            sourceType = args[++i];
        } else if ([arg isEqualToString:@"--visibility"] && i + 2 < [args count]) {
            visibilityId = args[++i];
            visibilityMode = args[++i];
        } else if ([arg isEqualToString:@"--spawn"] && i + 1 < [args count]) {
            spawnId = args[++i];
        } else if ([arg isEqualToString:@"--clone"] && i + 1 < [args count]) {
            cloneId = args[++i];
        } else if ([arg isEqualToString:@"--name"] && i + 1 < [args count]) {
            name = args[++i];
        } else if ([arg isEqualToString:@"--ports"] && i + 1 < [args count]) {
            ports = args[++i];
        } else if ([arg isEqualToString:@"--grant"] && i + 1 < [args count]) {
            grantId = args[++i];
        } else if ([arg isEqualToString:@"--revoke"] && i + 1 < [args count]) {
            revokeId = args[++i];
        } else if ([arg isEqualToString:@"--trusted"] && i + 1 < [args count]) {
            trustedId = args[++i];
        } else if ([arg isEqualToString:@"--trusted-key"] && i + 1 < [args count]) {
            trustedKey = args[++i];
        } else if ([arg isEqualToString:@"--transfer"] && i + 1 < [args count]) {
            transferId = args[++i];
        } else if ([arg isEqualToString:@"--to-key"] && i + 1 < [args count]) {
            toKey = args[++i];
        }
    }

    if (listMode) {
        NSDictionary* result = apiRequestCLI(@"/images", @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (infoId) {
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@", infoId];
        NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (deleteId) {
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@", deleteId];
        NSInteger statusCode = 0;
        NSDictionary* response = apiRequestWithStatusCLI(endpoint, @"DELETE", nil, publicKey, secretKey, &statusCode);

        if (statusCode == 428) {
            if (handleSudoChallenge(response, @"DELETE", endpoint, nil, publicKey, secretKey)) {
                printf("%sImage deleted: %s%s\n", [GREEN UTF8String], [deleteId UTF8String], [RESET UTF8String]);
            } else {
                exit(1);
            }
        } else if (statusCode >= 200 && statusCode < 300) {
            printf("%sImage deleted: %s%s\n", [GREEN UTF8String], [deleteId UTF8String], [RESET UTF8String]);
        } else {
            if (!UNPrintErrorHint(statusCode, response, nil)) {
                fprintf(stderr, "%sError: HTTP %ld%s\n", [RED UTF8String], (long)statusCode, [RESET UTF8String]);
            }
            exit(1);
        }
        return;
    }

    if (lockId) {
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/lock", lockId];
        apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
        printf("%sImage locked: %s%s\n", [GREEN UTF8String], [lockId UTF8String], [RESET UTF8String]);
        return;
    }

    if (unlockId) {
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/unlock", unlockId];
        NSInteger statusCode = 0;
        NSDictionary* response = apiRequestWithStatusCLI(endpoint, @"POST", @{}, publicKey, secretKey, &statusCode);

        if (statusCode == 428) {
            if (handleSudoChallenge(response, @"POST", endpoint, @"{}", publicKey, secretKey)) {
                printf("%sImage unlocked: %s%s\n", [GREEN UTF8String], [unlockId UTF8String], [RESET UTF8String]);
            } else {
                exit(1);
            }
        } else if (statusCode >= 200 && statusCode < 300) {
            printf("%sImage unlocked: %s%s\n", [GREEN UTF8String], [unlockId UTF8String], [RESET UTF8String]);
        } else {
            if (!UNPrintErrorHint(statusCode, response, nil)) {
                fprintf(stderr, "%sError: HTTP %ld%s\n", [RED UTF8String], (long)statusCode, [RESET UTF8String]);
            }
            exit(1);
        }
        return;
    }

    if (publishId) {
        if (!sourceType) {
            fprintf(stderr, "%sError: --publish requires --source-type (service or snapshot)%s\n",
                    [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:@{
            @"source_type": sourceType,
            @"source_id": publishId
        }];
        if (name) payload[@"name"] = name;

        NSDictionary* result = apiRequestCLI(@"/images/publish", @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%sImage published%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (visibilityId && visibilityMode) {
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/visibility", visibilityId];
        NSDictionary* payload = @{@"visibility": visibilityMode};
        apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        printf("%sImage visibility set to %s: %s%s\n", [GREEN UTF8String], [visibilityMode UTF8String], [visibilityId UTF8String], [RESET UTF8String]);
        return;
    }

    if (spawnId) {
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/spawn", spawnId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (name) payload[@"name"] = name;
        if (ports) {
            NSArray* portStrings = [ports componentsSeparatedByString:@","];
            NSMutableArray* portNumbers = [NSMutableArray array];
            for (NSString* p in portStrings) {
                [portNumbers addObject:@([p intValue])];
            }
            payload[@"ports"] = portNumbers;
        }

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%sService spawned from image%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (cloneId) {
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/clone", cloneId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (name) payload[@"name"] = name;

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%sImage cloned%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (grantId) {
        if (!trustedKey) {
            fprintf(stderr, "%sError: --grant requires --trusted-key%s\n", [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/grant", grantId];
        NSDictionary* payload = @{@"trusted_api_key": trustedKey};
        apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        printf("%sAccess granted to %s%s\n", [GREEN UTF8String], [trustedKey UTF8String], [RESET UTF8String]);
        return;
    }

    if (revokeId) {
        if (!trustedKey) {
            fprintf(stderr, "%sError: --revoke requires --trusted-key%s\n", [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/revoke", revokeId];
        NSDictionary* payload = @{@"trusted_api_key": trustedKey};
        apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        printf("%sAccess revoked from %s%s\n", [GREEN UTF8String], [trustedKey UTF8String], [RESET UTF8String]);
        return;
    }

    if (trustedId) {
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/trusted", trustedId];
        NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (transferId) {
        if (!toKey) {
            fprintf(stderr, "%sError: --transfer requires --to-key%s\n", [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/transfer", transferId];
        NSDictionary* payload = @{@"to_api_key": toKey};
        NSInteger statusCode = 0;
        NSDictionary* response = apiRequestWithStatusCLI(endpoint, @"POST", payload, publicKey, secretKey, &statusCode);

        if (statusCode == 428) {
            NSData* bodyData = [NSJSONSerialization dataWithJSONObject:payload options:0 error:nil];
            NSString* bodyStr = [[NSString alloc] initWithData:bodyData encoding:NSUTF8StringEncoding];
            if (handleSudoChallenge(response, @"POST", endpoint, bodyStr, publicKey, secretKey)) {
                printf("%sImage transferred to %s%s\n", [GREEN UTF8String], [toKey UTF8String], [RESET UTF8String]);
            } else {
                exit(1);
            }
        } else if (statusCode >= 200 && statusCode < 300) {
            printf("%sImage transferred to %s%s\n", [GREEN UTF8String], [toKey UTF8String], [RESET UTF8String]);
        } else {
            if (!UNPrintErrorHint(statusCode, response, nil)) {
                fprintf(stderr, "%sError: HTTP %ld%s\n", [RED UTF8String], (long)statusCode, [RESET UTF8String]);
            }
            exit(1);
        }
        return;
    }

    fprintf(stderr, "%sError: Use --list, --info, --delete, --lock, --unlock, --publish, --visibility, --spawn, --clone, --grant, --revoke, --trusted, or --transfer%s\n",
            [RED UTF8String], [RESET UTF8String]);
    exit(1);
}

// ============================================================================
// Snapshot Command
// ============================================================================

void cmdSnapshot(NSArray* args) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);

    BOOL listMode = NO;
    NSString* infoId = nil;
    NSString* sessionId = nil;
    NSString* serviceId = nil;
    NSString* restoreId = nil;
    NSString* deleteId = nil;
    NSString* lockId = nil;
    NSString* unlockId = nil;
    NSString* cloneId = nil;
    NSString* cloneType = nil;
    NSString* name = nil;
    NSString* ports = nil;
    BOOL hot = NO;

    for (NSUInteger i = 0; i < [args count]; i++) {
        NSString* arg = args[i];
        if ([arg isEqualToString:@"--list"] || [arg isEqualToString:@"-l"]) {
            listMode = YES;
        } else if ([arg isEqualToString:@"--info"] && i + 1 < [args count]) {
            infoId = args[++i];
        } else if ([arg isEqualToString:@"--session"] && i + 1 < [args count]) {
            sessionId = args[++i];
        } else if ([arg isEqualToString:@"--service"] && i + 1 < [args count]) {
            serviceId = args[++i];
        } else if ([arg isEqualToString:@"--restore"] && i + 1 < [args count]) {
            restoreId = args[++i];
        } else if ([arg isEqualToString:@"--delete"] && i + 1 < [args count]) {
            deleteId = args[++i];
        } else if ([arg isEqualToString:@"--lock"] && i + 1 < [args count]) {
            lockId = args[++i];
        } else if ([arg isEqualToString:@"--unlock"] && i + 1 < [args count]) {
            unlockId = args[++i];
        } else if ([arg isEqualToString:@"--clone"] && i + 1 < [args count]) {
            cloneId = args[++i];
        } else if ([arg isEqualToString:@"--clone-type"] && i + 1 < [args count]) {
            cloneType = args[++i];
        } else if ([arg isEqualToString:@"--name"] && i + 1 < [args count]) {
            name = args[++i];
        } else if ([arg isEqualToString:@"--ports"] && i + 1 < [args count]) {
            ports = args[++i];
        } else if ([arg isEqualToString:@"--hot"]) {
            hot = YES;
        }
    }

    if (listMode) {
        NSDictionary* result = apiRequestCLI(@"/snapshots", @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (infoId) {
        NSString* endpoint = [NSString stringWithFormat:@"/snapshots/%@", infoId];
        NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (sessionId) {
        NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@/snapshot", sessionId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (name) payload[@"name"] = name;
        if (hot) payload[@"hot"] = @YES;

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%sSnapshot created%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (serviceId) {
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/snapshot", serviceId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (name) payload[@"name"] = name;
        if (hot) payload[@"hot"] = @YES;

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%sSnapshot created%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (restoreId) {
        NSString* endpoint = [NSString stringWithFormat:@"/snapshots/%@/restore", restoreId];
        NSDictionary* result = apiRequestCLI(endpoint, @"POST", @{}, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%sSnapshot restored%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (deleteId) {
        NSString* endpoint = [NSString stringWithFormat:@"/snapshots/%@", deleteId];
        NSInteger statusCode = 0;
        NSDictionary* response = apiRequestWithStatusCLI(endpoint, @"DELETE", nil, publicKey, secretKey, &statusCode);

        if (statusCode == 428) {
            if (handleSudoChallenge(response, @"DELETE", endpoint, nil, publicKey, secretKey)) {
                printf("%sSnapshot deleted: %s%s\n", [GREEN UTF8String], [deleteId UTF8String], [RESET UTF8String]);
            } else {
                exit(1);
            }
        } else if (statusCode >= 200 && statusCode < 300) {
            printf("%sSnapshot deleted: %s%s\n", [GREEN UTF8String], [deleteId UTF8String], [RESET UTF8String]);
        } else {
            if (!UNPrintErrorHint(statusCode, response, nil)) {
                fprintf(stderr, "%sError: HTTP %ld%s\n", [RED UTF8String], (long)statusCode, [RESET UTF8String]);
            }
            exit(1);
        }
        return;
    }

    if (lockId) {
        NSString* endpoint = [NSString stringWithFormat:@"/snapshots/%@/lock", lockId];
        apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
        printf("%sSnapshot locked: %s%s\n", [GREEN UTF8String], [lockId UTF8String], [RESET UTF8String]);
        return;
    }

    if (unlockId) {
        NSString* endpoint = [NSString stringWithFormat:@"/snapshots/%@/unlock", unlockId];
        NSInteger statusCode = 0;
        NSDictionary* response = apiRequestWithStatusCLI(endpoint, @"POST", @{}, publicKey, secretKey, &statusCode);

        if (statusCode == 428) {
            if (handleSudoChallenge(response, @"POST", endpoint, @"{}", publicKey, secretKey)) {
                printf("%sSnapshot unlocked: %s%s\n", [GREEN UTF8String], [unlockId UTF8String], [RESET UTF8String]);
            } else {
                exit(1);
            }
        } else if (statusCode >= 200 && statusCode < 300) {
            printf("%sSnapshot unlocked: %s%s\n", [GREEN UTF8String], [unlockId UTF8String], [RESET UTF8String]);
        } else {
            if (!UNPrintErrorHint(statusCode, response, nil)) {
                fprintf(stderr, "%sError: HTTP %ld%s\n", [RED UTF8String], (long)statusCode, [RESET UTF8String]);
            }
            exit(1);
        }
        return;
    }

    if (cloneId) {
        NSString* endpoint = [NSString stringWithFormat:@"/snapshots/%@/clone", cloneId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        payload[@"clone_type"] = cloneType ?: @"session";
        if (name) payload[@"name"] = name;
        if (ports) {
            NSArray* portStrings = [ports componentsSeparatedByString:@","];
            NSMutableArray* portNumbers = [NSMutableArray array];
            for (NSString* p in portStrings) {
                [portNumbers addObject:@([p intValue])];
            }
            payload[@"ports"] = portNumbers;
        }

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%sSnapshot cloned%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    fprintf(stderr, "%sError: Use --list, --info, --session, --service, --restore, --delete, --lock, --unlock, or --clone%s\n",
            [RED UTF8String], [RESET UTF8String]);
    exit(1);
}

// ============================================================================
// Logs Command
// ============================================================================

// un paas logs: portal GET /logs/{source}[/stream] (partner log access).
// HMAC signs the path only ("ts:GET:/logs/{source}:"), as the portal verifies conn.request_path.

static NSString* UNPaasEncode(NSString* v) {
    NSCharacterSet* ok = [NSCharacterSet characterSetWithCharactersInString:
        @"abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._~"];
    return [v stringByAddingPercentEncodingWithAllowedCharacters:ok] ?: v;
}

static NSString* UNPaasQuery(NSInteger lines, NSString* since, NSString* grep, NSString* level) {
    NSMutableArray* parts = [NSMutableArray array];
    if (lines > 0) [parts addObject:[NSString stringWithFormat:@"lines=%ld", (long)lines]];
    if ([since length] > 0) [parts addObject:[@"since=" stringByAppendingString:UNPaasEncode(since)]];
    if ([grep length] > 0) [parts addObject:[@"grep=" stringByAppendingString:UNPaasEncode(grep)]];
    if ([level length] > 0) [parts addObject:[@"level=" stringByAppendingString:UNPaasEncode(level)]];
    return [parts count] ? [@"?" stringByAppendingString:[parts componentsJoinedByString:@"&"]] : @"";
}

static NSMutableURLRequest* UNPaasRequest(NSString* path, NSString* query, NSString* publicKey, NSString* secretKey) {
    NSURL* url = [NSURL URLWithString:[NSString stringWithFormat:@"%@%@%@", UN_PORTAL_BASE, path, query]];
    NSMutableURLRequest* request = [NSMutableURLRequest requestWithURL:url];
    request.HTTPMethod = @"GET";
    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    [request setValue:[@"Bearer " stringByAppendingString:publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:UNComputeSignature(secretKey ?: @"", timestamp, @"GET", path, @"") forHTTPHeaderField:@"X-Signature"];
    return request;
}

static NSString* UNPaasCursorPath(void) {
    NSString* home = [[[NSProcessInfo processInfo] environment] objectForKey:@"HOME"];
    return [home length] ? [home stringByAppendingPathComponent:@".unsandbox/paas_log_cursor"] : nil;
}

static NSString* UNPaasCursorRead(void) {
    NSString* p = UNPaasCursorPath();
    NSString* txt = p ? [NSString stringWithContentsOfFile:p encoding:NSUTF8StringEncoding error:nil] : nil;
    long ts = txt ? atol([txt UTF8String]) : 0;
    if (ts <= 0) return nil;
    long ago = (long)[[NSDate date] timeIntervalSince1970] - ts;
    return [NSString stringWithFormat:@"%lds", ago < 5 ? 5L : ago];
}

static void UNPaasCursorWrite(void) {
    NSString* p = UNPaasCursorPath();
    if (!p) return;
    mkdir([[p stringByDeletingLastPathComponent] fileSystemRepresentation], 0700);
    NSString* now = [NSString stringWithFormat:@"%ld\n", (long)[[NSDate date] timeIntervalSince1970]];
    [now writeToFile:p atomically:YES encoding:NSUTF8StringEncoding error:nil];
}

static void UNPaasTagged(NSString* src, NSString* line) {
    printf("\033[36m%-12s\033[0m %s\n", [src UTF8String], [line UTF8String]);
    fflush(stdout);
}

@interface UNPaasSSEDelegate : NSObject <NSURLSessionDataDelegate>
@property (nonatomic) NSInteger status;
@property (nonatomic) BOOL failed;
@property (nonatomic, strong) NSDate* lastRecv;
@property (nonatomic, strong) NSMutableData* buf;
@property (nonatomic, strong) NSMutableData* errBody;
@property (nonatomic, copy) NSString* retryAfter;
@property (nonatomic) dispatch_semaphore_t done;
@end

@implementation UNPaasSSEDelegate
- (void)URLSession:(NSURLSession*)session dataTask:(NSURLSessionDataTask*)dataTask
    didReceiveResponse:(NSURLResponse*)response completionHandler:(void (^)(NSURLSessionResponseDisposition))completionHandler {
    self.status = [(NSHTTPURLResponse*)response statusCode];
    self.retryAfter = UNRetryAfterHeader((NSHTTPURLResponse*)response);
    completionHandler(NSURLSessionResponseAllow);
}
- (void)URLSession:(NSURLSession*)session dataTask:(NSURLSessionDataTask*)dataTask didReceiveData:(NSData*)data {
    if (self.status != 200) {
        // Keep the (bounded) error body so we can show our API's message
        if (!self.errBody) self.errBody = [NSMutableData data];
        if ([self.errBody length] < 65536) [self.errBody appendData:data];
        return;
    }
    if (!self.buf) self.buf = [NSMutableData data];
    [self.buf appendData:data];
    NSData* sep = [@"\n\n" dataUsingEncoding:NSUTF8StringEncoding];
    while (1) {
        NSRange r = [self.buf rangeOfData:sep options:0 range:NSMakeRange(0, [self.buf length])];
        if (r.location == NSNotFound) break;
        NSString* ev = [[NSString alloc] initWithData:[self.buf subdataWithRange:NSMakeRange(0, r.location)] encoding:NSUTF8StringEncoding];
        [self.buf replaceBytesInRange:NSMakeRange(0, r.location + r.length) withBytes:NULL length:0];
        for (NSString* line in [ev componentsSeparatedByString:@"\n"]) {
            if (![line hasPrefix:@"data: "]) continue;
            NSString* payload = [line substringFromIndex:6];
            if ([payload isEqualToString:@":keepalive"]) continue;
            self.lastRecv = [NSDate date];
            id obj = [NSJSONSerialization JSONObjectWithData:[payload dataUsingEncoding:NSUTF8StringEncoding] options:0 error:nil];
            if ([obj isKindOfClass:[NSDictionary class]]) {
                NSString* l = obj[@"line"]; NSString* src = obj[@"source"];
                if ([l isKindOfClass:[NSString class]]) {
                    if ([src isKindOfClass:[NSString class]]) UNPaasTagged(src, l);
                    else { printf("%s\n", [l UTF8String]); fflush(stdout); }
                }
            } else {
                printf("%s\n", [payload UTF8String]); fflush(stdout);
            }
        }
    }
}
// Never follow redirects: HMAC headers must not leak to another host
- (void)URLSession:(NSURLSession*)session task:(NSURLSessionTask*)task
    willPerformHTTPRedirection:(NSHTTPURLResponse*)response
                    newRequest:(NSURLRequest*)request
             completionHandler:(void (^)(NSURLRequest*))completionHandler {
    completionHandler(nil);
}
- (void)URLSession:(NSURLSession*)session task:(NSURLSessionTask*)task didCompleteWithError:(NSError*)error {
    if (error) self.failed = YES;
    dispatch_semaphore_signal(self.done);
}
@end

static int UNPaasStream(NSString* source, NSString* grep, NSString* level, NSString* publicKey, NSString* secretKey) {
    NSString* path = [NSString stringWithFormat:@"/logs/%@/stream", source];
    fprintf(stderr, "Streaming %s logs... (Ctrl+C to stop)\n", [source UTF8String]);
    unsigned delay = 2;
    BOOL reconnect = NO;
    NSDate* lastRecv = nil;
    while (1) {
        NSString* since = nil;
        if (reconnect && lastRecv) {
            long gap = (long)(-[lastRecv timeIntervalSinceNow]) + 5;
            since = [NSString stringWithFormat:@"%lds", gap < 10 ? 10L : gap];
        }
        // Fresh HMAC headers each connection (timestamps expire)
        NSMutableURLRequest* request = UNPaasRequest(path, UNPaasQuery(0, since, grep, level), publicKey, secretKey);
        [request setValue:@"text/event-stream" forHTTPHeaderField:@"Accept"];
        request.timeoutInterval = 120;
        UNPaasSSEDelegate* d = [[UNPaasSSEDelegate alloc] init];
        d.done = dispatch_semaphore_create(0);
        d.lastRecv = lastRecv;
        NSURLSession* session = [NSURLSession sessionWithConfiguration:[NSURLSessionConfiguration defaultSessionConfiguration]
                                                              delegate:d delegateQueue:nil];
        NSDate* started = [NSDate date];
        [[session dataTaskWithRequest:request] resume];
        dispatch_semaphore_wait(d.done, DISPATCH_TIME_FOREVER);
        [session finishTasksAndInvalidate];
        lastRecv = d.lastRecv;
        if (-[started timeIntervalSinceNow] > 30) delay = 2;
        NSInteger st = d.status;
        // 402 / credit-required 403 / 429: API message, top-up URL, retry hint
        if (st != 200 && UNPrintErrorHint(st, UNParseErrorBody(d.errBody), d.retryAfter)) return 1;
        if (st == 401 || st == 403) {
            fprintf(stderr, "Error: HTTP %ld (auth failed)\n", (long)st);
            return 1;
        }
        if (st == 200 || st == 0 || st >= 500) {
            sleep(delay);
            delay = delay * 2 > 30 ? 30 : delay * 2;
            reconnect = YES;
            continue;
        }
        fprintf(stderr, "Error: HTTP %ld\n", (long)st);
        return 1;
    }
}

static void UNPaasHelp(void) {
    fprintf(stderr,
        "Usage: un paas logs [options]\n\n"
        "Fetch or stream PaaS production logs.\n\n"
        "Sources:\n"
        "  --all              All sources (default)\n"
        "  --api              API server logs\n"
        "  --portal           Portal server logs\n"
        "  --pool NODE        Pool node logs (e.g., cammy, ai)\n"
        "  --source SOURCE    Source string (api, portal, pool/cammy, all)\n\n"
        "Options:\n"
        "  --lines N, -n N    Number of lines (default: 100, max: 10000)\n"
        "  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)\n"
        "  --grep PATTERN     Filter log lines by pattern\n"
        "  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit\n"
        "  --follow, -f       Follow logs in real-time (Ctrl+C to stop)\n"
        "  --json             Output raw JSON response\n"
        "  -p KEY             Public key\n"
        "  -k KEY             Secret key\n"
        "  -h                 Show this help\n\n"
        "Requires a partner API key with log access enabled.\n");
}

/** `un paas logs [options]` (also reached as the older `un logs`). Returns the exit code. */
int cmdPaasLogs(NSArray* args) {
    NSString* source = @"all";
    NSInteger lines = 100;
    NSString *since = nil, *grepPattern = nil, *level = nil, *cliPk = nil, *cliSk = nil;
    BOOL follow = NO, json = NO;
    NSUInteger n = [args count];
    for (NSUInteger i = 0; i < n; i++) {
        NSString* a = args[i];
        BOOL hasNext = i + 1 < n;
        if ([a isEqualToString:@"-p"] && hasNext) cliPk = args[++i];
        else if ([a isEqualToString:@"-k"] && hasNext) cliSk = args[++i];
        else if ([a isEqualToString:@"--account"] && hasNext) g_accountIndex = [args[++i] integerValue];
        else if ([a isEqualToString:@"--source"] && hasNext) source = args[++i];
        else if ([a isEqualToString:@"--all"]) source = @"all";
        else if ([a isEqualToString:@"--api"]) source = @"api";
        else if ([a isEqualToString:@"--portal"]) source = @"portal";
        else if ([a isEqualToString:@"--pool"] && hasNext) source = [@"pool/" stringByAppendingString:args[++i]];
        else if (([a isEqualToString:@"--lines"] || [a isEqualToString:@"-n"]) && hasNext) {
            lines = [args[++i] integerValue];
            if (lines < 1) lines = 1;
            if (lines > 10000) lines = 10000;
        }
        else if ([a isEqualToString:@"--since"] && hasNext) since = args[++i];
        else if ([a isEqualToString:@"--grep"] && hasNext) grepPattern = args[++i];
        else if (([a isEqualToString:@"--level"] || [a isEqualToString:@"-l"]) && hasNext) level = args[++i];
        else if ([a isEqualToString:@"--follow"] || [a isEqualToString:@"-f"]) follow = YES;
        else if ([a isEqualToString:@"--json"]) json = YES;
        else if ([a isEqualToString:@"-h"] || [a isEqualToString:@"--help"]) { UNPaasHelp(); return 0; }
    }

    NSString *publicKey = nil, *secretKey = nil;
    if ([cliPk length] && [cliSk length]) { publicKey = cliPk; secretKey = cliSk; }
    else UNGetApiKeysCLI(&publicKey, &secretKey);

    if (follow) return UNPaasStream(source, grepPattern, level, publicKey, secretKey);

    if (!since) since = UNPaasCursorRead() ?: @"5m";
    NSString* path = [@"/logs/" stringByAppendingString:source];
    NSMutableURLRequest* request = UNPaasRequest(path, UNPaasQuery(lines, since, grepPattern, level), publicKey, secretKey);
    request.timeoutInterval = 60;
    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* data = UNSendSynchronousRequest(request, &response, &error);
    NSInteger status = [response statusCode];
    if (!response) {
        fprintf(stderr, "Error: Network error fetching logs: %s\n", [[error localizedDescription] UTF8String]);
        return 1;
    }
    id obj = data ? [NSJSONSerialization JSONObjectWithData:data options:0 error:nil] : nil;
    if (status != 200) {
        NSDictionary* errJson = [obj isKindOfClass:[NSDictionary class]] ? obj : nil;
        // 402 / credit-required 403 / 429: API message, top-up URL, retry hint
        if (UNPrintErrorHint(status, errJson, UNRetryAfterHeader(response))) return 1;
        NSString* err = errJson[@"error"];
        if ([err isKindOfClass:[NSString class]]) fprintf(stderr, "Error: HTTP %ld — %s\n", (long)status, [err UTF8String]);
        else fprintf(stderr, "Error: HTTP %ld\n", (long)status);
        return 1;
    }
    UNPaasCursorWrite();
    if (json) {
        printf("%s\n", [[[NSString alloc] initWithData:data encoding:NSUTF8StringEncoding] UTF8String]);
        return 0;
    }
    NSArray* entries = [obj isKindOfClass:[NSDictionary class]] ? obj[@"lines"] : nil;
    if (![entries isKindOfClass:[NSArray class]]) {
        fprintf(stderr, "Error: Invalid response format\n");
        return 1;
    }
    for (id e in entries) {
        if ([e isKindOfClass:[NSString class]]) printf("%s\n", [e UTF8String]);
        else if ([e isKindOfClass:[NSDictionary class]] && [e[@"line"] isKindOfClass:[NSString class]]) {
            if ([e[@"source"] isKindOfClass:[NSString class]]) UNPaasTagged(e[@"source"], e[@"line"]);
            else printf("%s\n", [e[@"line"] UTF8String]);
        }
    }
    fflush(stdout);
    return 0;
}

void cmdLogs(NSArray* args) {
    exit(cmdPaasLogs(args));
}

// ============================================================================
// Health Command
// ============================================================================

void cmdHealth(void) {
    NSURL* url = [NSURL URLWithString:[NSString stringWithFormat:@"%@/health", UN_API_BASE]];
    NSMutableURLRequest* request = [NSMutableURLRequest requestWithURL:url];
    request.HTTPMethod = @"GET";
    request.timeoutInterval = 10;

    dispatch_semaphore_t semaphore = dispatch_semaphore_create(0);
    __block NSDictionary* responseData = nil;
    __block NSInteger statusCode = 0;

    NSURLSessionDataTask* task = [UNSharedSession() dataTaskWithRequest:request
        completionHandler:^(NSData* data, NSURLResponse* response, NSError* error) {
            NSHTTPURLResponse* httpResponse = (NSHTTPURLResponse*)response;
            statusCode = httpResponse.statusCode;
            if (data) {
                responseData = [NSJSONSerialization JSONObjectWithData:data options:0 error:nil];
            }
            dispatch_semaphore_signal(semaphore);
        }];
    [task resume];
    dispatch_semaphore_wait(semaphore, DISPATCH_TIME_FOREVER);

    if (statusCode == 200) {
        printf("%sAPI is healthy%s\n", [GREEN UTF8String], [RESET UTF8String]);
    } else {
        printf("%sAPI may be unhealthy%s\n", [RED UTF8String], [RESET UTF8String]);
    }

    if (responseData) {
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:responseData options:NSJSONWritingPrettyPrinted error:nil];
        NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
        printf("%s\n", [jsonString UTF8String]);
    }
}

// ============================================================================
// Version Command
// ============================================================================

void cmdVersion(void) {
    printf("un.m version 1.0.0\n");
    printf("API: %s\n", [UN_API_BASE UTF8String]);
    printf("Portal: %s\n", [UN_PORTAL_BASE UTF8String]);
}

void cmdLanguages(BOOL jsonOutput) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);

    NSDictionary* result = apiRequestCLI(@"/languages", @"GET", nil, publicKey, secretKey);
    NSArray* languages = result[@"languages"];

    if (jsonOutput) {
        // Output as JSON array
        NSError* error = nil;
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:languages options:0 error:&error];
        if (!error && jsonData) {
            NSString* jsonString = [[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding];
            printf("%s\n", [jsonString UTF8String]);
        }
    } else {
        // Output one language per line
        for (NSString* lang in languages) {
            printf("%s\n", [lang UTF8String]);
        }
    }
}

void showHelp(void) {
    printf("unsandbox - Execute code in secure sandboxes\n\n");
    printf("Usage:\n");
    printf("  un.m [options] <source_file>\n");
    printf("  un.m session [options]\n");
    printf("  un.m service [options]\n");
    printf("  un.m image [options]\n");
    printf("  un.m languages [--json]\n");
    printf("  un.m key [options]\n");
    printf("  un.m key --buy-credit          Open portal to buy credit\n");
    printf("  un.m key --rotate              Rotate this key's secret (sudo OTP), update accounts.csv\n");
    printf("  un.m key --rotate --otp CODE   Finish a rotation started without a terminal\n");
    printf("  un.m paas logs [options]       Platform logs (partner keys; un.m paas logs -h)\n\n");
    printf("Execute options:\n");
    printf("  -e KEY=VALUE    Environment variable (multiple allowed)\n");
    printf("  -f FILE         Input file (multiple allowed)\n");
    printf("  -a              Return artifacts\n");
    printf("  -o DIR          Output directory for artifacts\n");
    printf("  -n MODE         Network mode (zerotrust|semitrusted)\n");
    printf("  -v N            vCPU count (1-8)\n");
    printf("  --os OS         Target OS: linux (default) or freebsd (execute, session, service)\n\n");
    printf("Session options:\n");
    printf("  --list          List active sessions\n");
    printf("  --kill ID       Terminate session\n");
    printf("  --shell NAME    Shell/REPL (default: bash)\n\n");
    printf("Service options:\n");
    printf("  --list          List services\n");
    printf("  --info ID       Get service details\n");
    printf("  --logs ID       Get service logs\n");
    printf("  --freeze ID     Freeze service\n");
    printf("  --unfreeze ID   Unfreeze service\n");
    printf("  --destroy ID    Destroy service\n");
    printf("  --name NAME     Create service with name\n");
    printf("  --ports PORTS   Comma-separated ports\n");
    printf("  --bootstrap CMD Bootstrap command\n\n");
    printf("Image options:\n");
    printf("  --list, -l          List all images\n");
    printf("  --info ID           Get image details\n");
    printf("  --delete ID         Delete an image\n");
    printf("  --lock ID           Lock image to prevent deletion\n");
    printf("  --unlock ID         Unlock image\n");
    printf("  --publish ID        Publish image from service/snapshot\n");
    printf("  --source-type TYPE  Source type: service or snapshot\n");
    printf("  --visibility ID MODE  Set visibility: private, unlisted, or public\n");
    printf("  --spawn ID          Spawn new service from image\n");
    printf("  --clone ID          Clone an image\n");
    printf("  --name NAME         Name for spawned service or cloned image\n");
    printf("  --ports PORTS       Ports for spawned service\n\n");
    printf("Languages options:\n");
    printf("  --json          Output as JSON array\n\n");
    printf("Library Usage:\n");
    printf("  #import \"un.m\"\n");
    printf("  UNClient *client = [[UNClient alloc] init];\n");
    printf("  NSDictionary *result = [client execute:@\"python\" code:@\"print('Hello')\"];\n");
}

// ============================================================================
// Main Entry Point
// ============================================================================

#ifndef UN_LIBRARY_ONLY

int main(int argc, const char* argv[]) {
    @autoreleasepool {
        if (argc < 2) {
            showHelp();
            return 1;
        }

        NSMutableArray* args = [NSMutableArray array];
        for (int i = 1; i < argc; i++) {
            [args addObject:[NSString stringWithUTF8String:argv[i]]];
        }

        // Global --os OS / --os=OS: remove it from args and validate it
        // before any credential lookup or request
        for (NSUInteger i = 0; i < [args count]; ) {
            NSString* a = args[i];
            NSString* value = nil;
            NSUInteger consumed = 0;
            if ([a isEqualToString:@"--os"]) {
                value = i + 1 < [args count] ? args[i + 1] : @"";
                consumed = i + 1 < [args count] ? 2 : 1;
            } else if ([a hasPrefix:@"--os="]) {
                value = [a substringFromIndex:5];
                consumed = 1;
            }
            if (consumed == 0) {
                i++;
                continue;
            }
            NSString* osError = nil;
            g_targetOS = UNNormalizeOS(value, &osError);
            if (!g_targetOS) {
                fprintf(stderr, "%sError: %s%s\n", [RED UTF8String], [osError UTF8String], [RESET UTF8String]);
                return 2;
            }
            [args removeObjectsInRange:NSMakeRange(i, consumed)];
        }
        if ([args count] == 0) {
            showHelp();
            return 1;
        }

        // Pre-scan for --account N before subcommand dispatch
        for (NSUInteger i = 0; i < [args count]; i++) {
            if ([args[i] isEqualToString:@"--account"] && i + 1 < [args count]) {
                g_accountIndex = [args[i + 1] integerValue];
                break;
            }
        }

        NSString* firstArg = args[0];

        if ([firstArg isEqualToString:@"--help"] || [firstArg isEqualToString:@"-h"]) {
            showHelp();
            return 0;
        }

        if ([firstArg isEqualToString:@"session"]) {
            cmdSession([args subarrayWithRange:NSMakeRange(1, [args count] - 1)]);
        } else if ([firstArg isEqualToString:@"service"]) {
            cmdService([args subarrayWithRange:NSMakeRange(1, [args count] - 1)]);
        } else if ([firstArg isEqualToString:@"image"]) {
            cmdImage([args subarrayWithRange:NSMakeRange(1, [args count] - 1)]);
        } else if ([firstArg isEqualToString:@"languages"]) {
            BOOL jsonOutput = NO;
            for (NSUInteger i = 1; i < [args count]; i++) {
                if ([args[i] isEqualToString:@"--json"]) {
                    jsonOutput = YES;
                }
            }
            cmdLanguages(jsonOutput);
        } else if ([firstArg isEqualToString:@"key"]) {
            cmdKey([args subarrayWithRange:NSMakeRange(1, [args count] - 1)]);
        } else if ([firstArg isEqualToString:@"snapshot"]) {
            cmdSnapshot([args subarrayWithRange:NSMakeRange(1, [args count] - 1)]);
        } else if ([firstArg isEqualToString:@"paas"]) {
            if ([args count] < 2 || ![args[1] isEqualToString:@"logs"]) {
                fprintf(stderr, "Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n");
                return 1;
            }
            return cmdPaasLogs([args subarrayWithRange:NSMakeRange(2, [args count] - 2)]);
        } else if ([firstArg isEqualToString:@"logs"]) {
            cmdLogs([args subarrayWithRange:NSMakeRange(1, [args count] - 1)]);
        } else if ([firstArg isEqualToString:@"health"]) {
            cmdHealth();
        } else if ([firstArg isEqualToString:@"version"] || [firstArg isEqualToString:@"--version"]) {
            cmdVersion();
        } else {
            cmdExecute(args);
        }
    }

    return 0;
}

#endif
