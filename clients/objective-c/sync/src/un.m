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
//   NSLog(@"%@", [result objectForKey:@"stdout"]);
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
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <fcntl.h>
#include <unistd.h>
#include <sys/types.h>
#include <sys/stat.h>

// ============================================================================
// Portability: Objective-C 1.0 (GNUstep GCC, MRC) and Apple Clang (ARC or MRC)
// ============================================================================
//
// Builds with GNUstep GCC: gcc $(gnustep-config --objc-flags) un.m -lgnustep-base -lobjc
// (no blocks, no libdispatch, no ARC, no literals/subscripting, no -lcrypto) and
// with Apple Clang: clang -framework Foundation [-fobjc-arc] un.m

#ifndef __has_feature
#define __has_feature(x) 0
#endif

#if __has_feature(objc_arc)
#define UN_STRONG strong
#define UN_RETAIN(x) (x)
#define UN_RELEASE(x) do { } while (0)
#define UN_AUTORELEASE(x) (x)
extern void* objc_autoreleasePoolPush(void);
extern void objc_autoreleasePoolPop(void* pool);
#define UN_POOL_TYPE void*
#define UN_POOL_NEW() objc_autoreleasePoolPush()
#define UN_POOL_DRAIN(p) objc_autoreleasePoolPop(p)
#else
#define UN_STRONG retain
#define UN_RETAIN(x) [(x) retain]
#define UN_RELEASE(x) [(x) release]
#define UN_AUTORELEASE(x) [(x) autorelease]
#define UN_POOL_TYPE NSAutoreleasePool*
#define UN_POOL_NEW() [[NSAutoreleasePool alloc] init]
#define UN_POOL_DRAIN(p) [(p) drain]
#endif

// ============================================================================
// SHA-256 / HMAC-SHA256 (FIPS 180-4, RFC 2104) - self-contained, no -lcrypto
// ============================================================================

#define UN_SHA256_DIGEST_LENGTH 32

typedef struct {
    uint32_t h[8];
    uint64_t total;
    unsigned char block[64];
    size_t used;
} UNSha256Ctx;

static const uint32_t UN_SHA256_K[64] = {
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
};

#define UN_ROTR(x, n) (((x) >> (n)) | ((x) << (32 - (n))))

static void UNSha256Transform(UNSha256Ctx* ctx, const unsigned char* p) {
    uint32_t w[64], a, b, c, d, e, f, g, h, t1, t2;
    int i;
    for (i = 0; i < 16; i++) {
        w[i] = ((uint32_t)p[i * 4] << 24) | ((uint32_t)p[i * 4 + 1] << 16) |
               ((uint32_t)p[i * 4 + 2] << 8) | (uint32_t)p[i * 4 + 3];
    }
    for (i = 16; i < 64; i++) {
        uint32_t s0 = UN_ROTR(w[i - 15], 7) ^ UN_ROTR(w[i - 15], 18) ^ (w[i - 15] >> 3);
        uint32_t s1 = UN_ROTR(w[i - 2], 17) ^ UN_ROTR(w[i - 2], 19) ^ (w[i - 2] >> 10);
        w[i] = w[i - 16] + s0 + w[i - 7] + s1;
    }
    a = ctx->h[0]; b = ctx->h[1]; c = ctx->h[2]; d = ctx->h[3];
    e = ctx->h[4]; f = ctx->h[5]; g = ctx->h[6]; h = ctx->h[7];
    for (i = 0; i < 64; i++) {
        t1 = h + (UN_ROTR(e, 6) ^ UN_ROTR(e, 11) ^ UN_ROTR(e, 25)) + ((e & f) ^ (~e & g)) + UN_SHA256_K[i] + w[i];
        t2 = (UN_ROTR(a, 2) ^ UN_ROTR(a, 13) ^ UN_ROTR(a, 22)) + ((a & b) ^ (a & c) ^ (b & c));
        h = g; g = f; f = e; e = d + t1;
        d = c; c = b; b = a; a = t1 + t2;
    }
    ctx->h[0] += a; ctx->h[1] += b; ctx->h[2] += c; ctx->h[3] += d;
    ctx->h[4] += e; ctx->h[5] += f; ctx->h[6] += g; ctx->h[7] += h;
}

static void UNSha256Init(UNSha256Ctx* ctx) {
    static const uint32_t iv[8] = {
        0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
    };
    memcpy(ctx->h, iv, sizeof(iv));
    ctx->total = 0;
    ctx->used = 0;
}

static void UNSha256Update(UNSha256Ctx* ctx, const void* data, size_t len) {
    const unsigned char* p = (const unsigned char*)data;
    ctx->total += len;
    while (len > 0) {
        size_t take = 64 - ctx->used;
        if (take > len) take = len;
        memcpy(ctx->block + ctx->used, p, take);
        ctx->used += take;
        p += take;
        len -= take;
        if (ctx->used == 64) {
            UNSha256Transform(ctx, ctx->block);
            ctx->used = 0;
        }
    }
}

static void UNSha256Final(UNSha256Ctx* ctx, unsigned char out[UN_SHA256_DIGEST_LENGTH]) {
    uint64_t bits = ctx->total * 8;
    unsigned char pad = 0x80, zero = 0, lenBytes[8];
    int i;
    UNSha256Update(ctx, &pad, 1);
    while (ctx->used != 56) UNSha256Update(ctx, &zero, 1);
    for (i = 0; i < 8; i++) lenBytes[i] = (unsigned char)(bits >> (56 - 8 * i));
    UNSha256Update(ctx, lenBytes, 8);
    for (i = 0; i < 8; i++) {
        out[i * 4] = (unsigned char)(ctx->h[i] >> 24);
        out[i * 4 + 1] = (unsigned char)(ctx->h[i] >> 16);
        out[i * 4 + 2] = (unsigned char)(ctx->h[i] >> 8);
        out[i * 4 + 3] = (unsigned char)ctx->h[i];
    }
}

/** SHA-256 digest of len bytes. */
static void UNSha256(const void* data, size_t len, unsigned char out[UN_SHA256_DIGEST_LENGTH]) {
    UNSha256Ctx ctx;
    UNSha256Init(&ctx);
    UNSha256Update(&ctx, data, len);
    UNSha256Final(&ctx, out);
}

/** HMAC-SHA256 (RFC 2104). */
static void UNHmacSha256(const void* key, size_t keyLen, const void* msg, size_t msgLen,
                         unsigned char out[UN_SHA256_DIGEST_LENGTH]) {
    unsigned char k[64], ipad[64], opad[64], inner[UN_SHA256_DIGEST_LENGTH];
    UNSha256Ctx ctx;
    int i;
    memset(k, 0, sizeof(k));
    if (keyLen > 64) UNSha256(key, keyLen, k);
    else if (keyLen > 0) memcpy(k, key, keyLen);
    for (i = 0; i < 64; i++) {
        ipad[i] = k[i] ^ 0x36;
        opad[i] = k[i] ^ 0x5c;
    }
    UNSha256Init(&ctx);
    UNSha256Update(&ctx, ipad, 64);
    UNSha256Update(&ctx, msg, msgLen);
    UNSha256Final(&ctx, inner);
    UNSha256Init(&ctx);
    UNSha256Update(&ctx, opad, 64);
    UNSha256Update(&ctx, inner, sizeof(inner));
    UNSha256Final(&ctx, out);
}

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
// Path-segment validation
// ============================================================================

/**
 * A resource ID is safe to interpolate into /jobs/, /sessions/, /services/,
 * /snapshots/ or /images/ URLs only when it is 1..256 chars of [A-Za-z0-9._-]
 * and never contains "..".
 */
BOOL UNIsValidPathId(NSString* resourceId) {
    if (![resourceId isKindOfClass:[NSString class]]) return NO;
    NSUInteger len = [resourceId length];
    if (len == 0 || len > 256) return NO;
    if ([resourceId rangeOfString:@".."].location != NSNotFound) return NO;
    {
        NSUInteger i;
        for (i = 0; i < len; i++) {
            unichar c = [resourceId characterAtIndex:i];
            if (!((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')
                  || c == '.' || c == '_' || c == '-')) {
                return NO;
            }
        }
    }
    return YES;
}

/** Library form: error dictionary for an invalid ID (nil when the ID is valid). */
NSDictionary* UNPathIdError(NSString* resourceId) {
    if (UNIsValidPathId(resourceId)) return nil;
    return [NSDictionary dictionaryWithObjectsAndKeys:
        @"invalid resource id: must be 1-256 chars of [A-Za-z0-9._-] and must not contain '..'", @"error",
        [NSNumber numberWithBool:NO], @"success", nil];
}

/** CLI form: print a clean error and exit 1 before any request is made. */
NSString* UNRequirePathId(NSString* resourceId) {
    if (!UNIsValidPathId(resourceId)) {
        NSString* shown = [resourceId isKindOfClass:[NSString class]] ? resourceId : @"";
        if ([shown length] > 64) shown = [[shown substringToIndex:64] stringByAppendingString:@"..."];
        fprintf(stderr, "%sError: invalid resource id '%s': must be 1-256 chars of [A-Za-z0-9._-]"
                " and must not contain '..'%s\n",
                [RED UTF8String], [shown UTF8String], [RESET UTF8String]);
        exit(1);
    }
    return resourceId;
}

/** CLI helper: parse comma-separated port list (strict ASCII digits, 1-65535). */
NSArray* UNParsePortsCLI(NSString* ports) {
    NSArray* portStrings = [ports componentsSeparatedByString:@","];
    NSMutableArray* portNumbers = [NSMutableArray array];
    NSEnumerator* pEnum = [portStrings objectEnumerator];
    NSString* p;
    while ((p = [pEnum nextObject]) != nil) {
        NSString* trimmed = [p stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceCharacterSet]];
        const char* s = [trimmed UTF8String];
        long val = 0;
        BOOL valid = (s != NULL && s[0] != '\0');
        const char* cp = s;
        while (valid && *cp != '\0') {
            if (*cp < '0' || *cp > '9') {
                valid = NO;
            } else {
                val = val * 10 + (*cp - '0');
                if (val > 65535) valid = NO;
            }
            cp++;
        }
        if (!valid || val < 1 || val > 65535) {
            fprintf(stderr, "%sError: Invalid port '%s' (must be integer 1-65535)%s\n",
                    [RED UTF8String], [trimmed UTF8String], [RESET UTF8String]);
            exit(1);
        }
        [portNumbers addObject:[NSNumber numberWithInt:(int)val]];
    }
    if ([portNumbers count] == 0) {
        fprintf(stderr, "%sError: Invalid port '' (must be integer 1-65535)%s\n",
                [RED UTF8String], [RESET UTF8String]);
        exit(1);
    }
    return portNumbers;
}

// ============================================================================
// Extension to Language Mapping
// ============================================================================

/**
 * Returns mapping from file extensions to language identifiers.
 */
NSDictionary* UNGetExtMap(void) {
    // Mirrors detect_language_from_extension() in clients/c/src/un.c (case-sensitive)
    return [NSDictionary dictionaryWithObjectsAndKeys:
        @"python", @"py",
        @"javascript", @"js",
        @"javascript", @"mjs",
        @"javascript", @"cjs",
        @"typescript", @"ts",
        @"ruby", @"rb",
        @"php", @"php",
        @"perl", @"pl",
        @"perl", @"pm",
        @"raku", @"raku",
        @"raku", @"rakumod",
        @"raku", @"p6",
        @"raku", @"pl6",
        @"bash", @"sh",
        @"bash", @"bash",
        @"r", @"r",
        @"r", @"R",
        @"lua", @"lua",
        @"go", @"go",
        @"rust", @"rs",
        @"c", @"c",
        @"cpp", @"cpp",
        @"cpp", @"cc",
        @"cpp", @"cxx",
        @"java", @"java",
        @"kotlin", @"kt",
        @"kotlin", @"kts",
        @"objc", @"m",
        @"csharp", @"cs",
        @"fsharp", @"fs",
        @"fsharp", @"fsx",
        @"haskell", @"hs",
        @"ocaml", @"ml",
        @"clojure", @"clj",
        @"scheme", @"scm",
        @"scheme", @"ss",
        @"erlang", @"erl",
        @"elixir", @"ex",
        @"elixir", @"exs",
        @"julia", @"jl",
        @"d", @"d",
        @"nim", @"nim",
        @"zig", @"zig",
        @"v", @"v",
        @"crystal", @"cr",
        @"dart", @"dart",
        @"groovy", @"groovy",
        @"fortran", @"f",
        @"fortran", @"f90",
        @"fortran", @"f95",
        @"fortran", @"f03",
        @"fortran", @"f08",
        @"commonlisp", @"lisp",
        @"commonlisp", @"cl",
        @"lumbda", @"lsp",
        @"cobol", @"cob",
        @"cobol", @"cbl",
        @"tcl", @"tcl",
        @"awk", @"awk",
        @"prolog", @"pro",
        @"prolog", @"p",
        @"forth", @"4th",
        @"forth", @"forth",
        @"forth", @"fth",
        @"powershell", @"ps1",
        nil];
}

// ============================================================================
// Error Classes
// ============================================================================

/**
 * UNError - Base error class for unsandbox SDK errors.
 */
@interface UNError : NSError
+ (id)errorWithMessage:(NSString*)message;
@end

@implementation UNError
+ (id)errorWithMessage:(NSString*)message {
    return [self errorWithDomain:@"com.unsandbox" code:1 userInfo:[NSDictionary dictionaryWithObjectsAndKeys:message, NSLocalizedDescriptionKey, nil]];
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
@interface UNExecutionError : UNError {
    int _exitCode;
    NSString* _stderrText;
}
@property (nonatomic) int exitCode;
@property (nonatomic, UN_STRONG) NSString* stderr;
@end

@implementation UNExecutionError
@synthesize exitCode = _exitCode;
@synthesize stderr = _stderrText;
#if !__has_feature(objc_arc)
- (void)dealloc {
    [_stderrText release];
    [super dealloc];
}
#endif
@end

/**
 * UNAPIError - API request failed.
 */
@interface UNAPIError : UNError {
    NSInteger _statusCode;
    NSString* _response;
}
@property (nonatomic) NSInteger statusCode;
@property (nonatomic, UN_STRONG) NSString* response;
@end

@implementation UNAPIError
@synthesize statusCode = _statusCode;
@synthesize response = _response;
#if !__has_feature(objc_arc)
- (void)dealloc {
    [_response release];
    [super dealloc];
}
#endif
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
 * Blocking HTTP loader on NSURLConnection + NSRunLoop. Works on both Apple
 * Foundation and GNUstep-base with no blocks and no libdispatch.
 *
 * Never follows redirects: our HMAC headers (Authorization, X-Signature) must
 * not leak to another host. The 3xx response is handed back to the caller.
 */
@interface UNURLLoader : NSObject {
    NSMutableData* _body;
    NSHTTPURLResponse* _response;
    NSError* _error;
    BOOL _done;
}
- (void)runRequest:(NSURLRequest*)request;
- (NSData*)body;
- (NSHTTPURLResponse*)response;
- (NSError*)error;
/** YES: enforce a hard deadline of timeoutInterval + 30s (off for streams). */
- (BOOL)usesDeadline;
@end

@implementation UNURLLoader

- (id)init {
    self = [super init];
    if (self) {
        _body = [[NSMutableData alloc] init];
    }
    return self;
}

#if !__has_feature(objc_arc)
- (void)dealloc {
    [_body release];
    [_response release];
    [_error release];
    [super dealloc];
}
#endif

- (NSData*)body { return _body; }
- (NSHTTPURLResponse*)response { return _response; }
- (NSError*)error { return _error; }
- (BOOL)usesDeadline { return YES; }

- (void)setFailure:(NSError*)error {
    if (_error != error) {
        UN_RELEASE(_error);
        _error = UN_RETAIN(error);
    }
    _done = YES;
}

- (void)runRequest:(NSURLRequest*)request {
    _done = NO;
    // initWithRequest:delegate: starts at once in this thread's run loop (default mode)
    NSURLConnection* conn = [[NSURLConnection alloc] initWithRequest:request delegate:self];
    if (!conn) {
        [self setFailure:[NSError errorWithDomain:@"com.unsandbox" code:-1
            userInfo:[NSDictionary dictionaryWithObjectsAndKeys:@"Cannot create connection", NSLocalizedDescriptionKey, nil]]];
        return;
    }
    NSRunLoop* runLoop = [NSRunLoop currentRunLoop];
    NSTimeInterval limit = [request timeoutInterval] > 0 ? [request timeoutInterval] : 60;
    NSDate* deadline = [NSDate dateWithTimeIntervalSinceNow:limit + 30];
    while (!_done) {
        UN_POOL_TYPE pool = UN_POOL_NEW();
        [runLoop runMode:NSDefaultRunLoopMode beforeDate:[NSDate dateWithTimeIntervalSinceNow:0.25]];
        if (!_done && [self usesDeadline] && [deadline timeIntervalSinceNow] < 0) {
            [conn cancel];
            [self setFailure:[NSError errorWithDomain:@"com.unsandbox" code:-2
                userInfo:[NSDictionary dictionaryWithObjectsAndKeys:@"The request timed out.", NSLocalizedDescriptionKey, nil]]];
        }
        UN_POOL_DRAIN(pool);
    }
    UN_RELEASE(conn);
}

// Never follow redirects: returning nil hands the 3xx response back to us
- (NSURLRequest*)connection:(NSURLConnection*)connection
            willSendRequest:(NSURLRequest*)request
           redirectResponse:(NSURLResponse*)redirectResponse {
    return redirectResponse ? nil : request;
}

- (void)connection:(NSURLConnection*)connection didReceiveResponse:(NSURLResponse*)response {
    if ([response isKindOfClass:[NSHTTPURLResponse class]] && _response != response) {
        UN_RELEASE(_response);
        _response = UN_RETAIN((NSHTTPURLResponse*)response);
    }
    [_body setLength:0];
}

- (void)connection:(NSURLConnection*)connection didReceiveData:(NSData*)data {
    [_body appendData:data];
}

- (void)connectionDidFinishLoading:(NSURLConnection*)connection {
    _done = YES;
}

- (void)connection:(NSURLConnection*)connection didFailWithError:(NSError*)error {
    [self setFailure:error];
}

@end

/**
 * Blocking request with redirects disabled (NSURLConnection's
 * sendSynchronousRequest always follows redirects).
 */
NSData* UNSendSynchronousRequest(NSURLRequest* request, NSHTTPURLResponse** outResponse, NSError** outError) {
    UNURLLoader* loader = UN_AUTORELEASE([[UNURLLoader alloc] init]);
    [loader runRequest:request];
    if (outResponse) *outResponse = [loader response];
    if (outError) *outError = [loader error];
    return [loader error] ? nil : [loader body];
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
    {
        NSEnumerator* kEnum = [headers keyEnumerator];
        id k;
        while ((k = [kEnum nextObject]) != nil) {
            if ([k isKindOfClass:[NSString class]] && [(NSString*)k caseInsensitiveCompare:@"Retry-After"] == NSOrderedSame) {
                id v = [headers objectForKey:k];
                return [v isKindOfClass:[NSString class]] ? v : [v description];
            }
        }
    }
    return nil;
}

/** Parse an error body as a JSON object; nil on anything else. */
NSDictionary* UNParseErrorBody(NSData* body) {
    if (!body || [body length] == 0) return nil;
    id obj = [NSJSONSerialization JSONObjectWithData:body options:0 error:NULL];
    return [obj isKindOfClass:[NSDictionary class]] ? obj : nil;
}

/** Our API's message (body "message", else "error"), or nil. */
NSString* UNExtractApiMessage(NSDictionary* json) {
    return UNNonEmptyString([json objectForKey:@"message"]) ?: UNNonEmptyString([json objectForKey:@"error"]);
}

/** Top-up URL: buy_credit_url, else fund.card_url, else topup_url. */
NSString* UNExtractUpgradeUrl(NSDictionary* json) {
    NSString* url = UNNonEmptyString([json objectForKey:@"buy_credit_url"]);
    if (!url && [[json objectForKey:@"fund"] isKindOfClass:[NSDictionary class]]) {
        url = UNNonEmptyString([[json objectForKey:@"fund"] objectForKey:@"card_url"]);
    }
    return url ?: UNNonEmptyString([json objectForKey:@"topup_url"]);
}

/** Retry hint in seconds: Retry-After header, else body retry_after_s / retry_after; -1 if unknown. */
NSInteger UNExtractRetryAfter(NSString* header, NSDictionary* json) {
    if ([header length] > 0) {
        NSScanner* sc = [NSScanner scannerWithString:header];
        NSInteger v = 0;
        if ([sc scanInteger:&v] && [sc isAtEnd] && v >= 0) return v;
        // HTTP-date form: fall through to body hint
    }
    {
        NSEnumerator* kEnum = [[NSArray arrayWithObjects:@"retry_after_s", @"retry_after", nil] objectEnumerator];
        NSString* k;
        while ((k = [kEnum nextObject]) != nil) {
            id v = [json objectForKey:k];
            if ([v isKindOfClass:[NSNumber class]] || [v isKindOfClass:[NSString class]]) {
                double d = [v doubleValue];
                if (d >= 0) return (NSInteger)ceil(d);
            }
        }
    }
    return -1;
}

/** True for 402, and for 403 responses that ask for credit/payment. */
BOOL UNIsCreditRequired(NSInteger status, NSDictionary* json) {
    if (status == 402) return YES;
    if (status != 403) return NO;
    if (UNExtractUpgradeUrl(json)) return YES;
    {
        NSEnumerator* kEnum = [[NSArray arrayWithObjects:@"error", @"code", nil] objectEnumerator];
        NSString* k;
        while ((k = [kEnum nextObject]) != nil) {
            id v = [json objectForKey:k];
            if (!v || v == [NSNull null]) continue;
            NSString* str = [[v description] lowercaseString];
            if ([str rangeOfString:@"credit"].location != NSNotFound ||
                [str rangeOfString:@"payment"].location != NSNotFound ||
                [str rangeOfString:@"insufficient"].location != NSNotFound) return YES;
        }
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
    NSString* raw = body ? UN_AUTORELEASE([[NSString alloc] initWithData:body encoding:NSUTF8StringEncoding]) : nil;
    NSMutableDictionary* out = [NSMutableDictionary dictionary];
    [out setObject:([raw length] ? raw : [NSString stringWithFormat:@"HTTP %ld", (long)status]) forKey:@"error"];
    [out setObject:[NSNumber numberWithInteger:status] forKey:@"status_code"];
    NSString* msg = UNExtractApiMessage(json);
    if (msg) [out setObject:msg forKey:@"api_message"];
    NSString* url = UNExtractUpgradeUrl(json);
    if (url) [out setObject:url forKey:@"upgrade_url"];
    NSInteger retry = UNExtractRetryAfter(UNRetryAfterHeader(response), json);
    if (retry >= 0) [out setObject:[NSNumber numberWithInteger:retry] forKey:@"retry_after_s"];
    [out setObject:[NSNumber numberWithBool:UNIsCreditRequired(status, json)] forKey:@"credit_required"];
    [out setObject:[NSNumber numberWithBool:(status == 429)] forKey:@"rate_limited"];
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
    unsigned char digest[UN_SHA256_DIGEST_LENGTH];

    UNHmacSha256(cKey, strlen(cKey), cMessage, strlen(cMessage), digest);

    NSMutableString* hex = [NSMutableString stringWithCapacity:UN_SHA256_DIGEST_LENGTH * 2];
    {
        int i;
        for (i = 0; i < UN_SHA256_DIGEST_LENGTH; i++) {
            [hex appendFormat:@"%02x", digest[i]];
        }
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

// Home directory: $HOME when set and non-empty, else nil. Callers skip
// ~/.unsandbox files (cache, cursor, accounts.csv) on nil rather than falling
// back to "." or "/tmp" or NSHomeDirectory() (which GNUstep may point at a
// shared default when HOME is unset).
static NSString* UNHomeDirectory(void) {
    NSString* home = [[[NSProcessInfo processInfo] environment] objectForKey:@"HOME"];
    return [home length] > 0 ? home : nil;
}

/**
 * Read a private file without following a symlink at path: open with
 * O_NOFOLLOW (a symlink, dangling or not, fails with ELOOP) and O_NONBLOCK
 * (so a planted FIFO cannot hang the open), then fstat and require a regular
 * file. Returns nil when missing, a symlink, not a regular file, or unreadable.
 */
static NSData* UNReadFileNofollow(NSString* path) {
    int fd;
    int fl;
    struct stat st;
    NSMutableData* buf;
    char chunk[4096];
    ssize_t n;

    if ([path length] == 0) return nil;
    fd = open([path fileSystemRepresentation], O_RDONLY | O_NOFOLLOW | O_NONBLOCK);
    if (fd < 0) return nil;
    if (fstat(fd, &st) != 0 || !S_ISREG(st.st_mode)) {
        close(fd);
        return nil;
    }
    fl = fcntl(fd, F_GETFL);
    if (fl >= 0) (void)fcntl(fd, F_SETFL, fl & ~O_NONBLOCK);
    buf = [NSMutableData data];
    for (;;) {
        n = read(fd, chunk, sizeof(chunk));
        if (n == 0) break;
        if (n < 0) {
            close(fd);
            return nil;
        }
        [buf appendBytes:chunk length:(NSUInteger)n];
    }
    close(fd);
    return buf;
}

/** UNReadFileNofollow decoded as UTF-8, or nil. */
static NSString* UNReadStringNofollow(NSString* path) {
    NSData* data = UNReadFileNofollow(path);
    if (!data) return nil;
    return UN_AUTORELEASE([[NSString alloc] initWithData:data encoding:NSUTF8StringEncoding]);
}

static BOOL UNWritePrivateAtomic(NSString* path, NSString* content);
static BOOL UNWritePrivateAtomicData(NSString* path, NSData* data, mode_t mode);
static BOOL UNIsSafeArtifactFilename(id name);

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
    // Refuse a symlinked accounts.csv (O_NOFOLLOW + regular-file check)
    NSString* content = UNReadStringNofollow(csvPath);
    *outPk = nil;
    *outSk = nil;
    if (!content) return;

    NSArray* lines = [content componentsSeparatedByString:@"\n"];
    NSInteger dataIndex = 0;
    {
        NSEnumerator* lineEnum = [lines objectEnumerator];
        NSString* line;
        while ((line = [lineEnum nextObject]) != nil) {
            NSString* trimmed = [line stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceAndNewlineCharacterSet]];
            if ([trimmed length] == 0 || [trimmed hasPrefix:@"#"]) continue;
            if (dataIndex == rowIndex) {
                NSArray* parts = [trimmed componentsSeparatedByString:@","];
                if ([parts count] >= 2) {
                    *outPk = [[parts objectAtIndex:0] stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceCharacterSet]];
                    *outSk = [[parts objectAtIndex:1] stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceCharacterSet]];
                }
                return;
            }
            dataIndex++;
        }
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
            @"or create ~/.unsandbox/accounts.csv, or pass credentials to initializer."];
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
    if ([home length] == 0) return nil;  // no home: skip caching
    return [home stringByAppendingPathComponent:@".unsandbox/languages.json"];
}

/**
 * Check if languages cache is valid (less than 1 hour old).
 */
BOOL UNIsCacheValid(void) {
    NSString* cachePath = UNLanguagesCachePath();
    struct stat st;
    double age;

    if (!cachePath) {
        return NO;
    }
    // lstat: a symlink (dangling or not) is never a valid cache
    if (lstat([cachePath fileSystemRepresentation], &st) != 0 || !S_ISREG(st.st_mode)) {
        return NO;
    }

    age = difftime(time(NULL), st.st_mtime);
    return age < UN_LANGUAGES_CACHE_TTL;
}

/**
 * Read languages from cache file.
 */
NSDictionary* UNReadLanguagesCache(void) {
    NSString* cachePath = UNLanguagesCachePath();
    NSData* data = UNReadFileNofollow(cachePath);  // refuses symlinks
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
    NSString* cacheDir;
    NSError* error = nil;
    NSData* jsonData;
    NSString* json;

    if (!cachePath) return;  // no home: skip caching
    cacheDir = [cachePath stringByDeletingLastPathComponent];

    // Create directory if needed (owner-only)
    mkdir([cacheDir fileSystemRepresentation], 0700);

    jsonData = [NSJSONSerialization dataWithJSONObject:data options:0 error:&error];
    if (!error && jsonData) {
        json = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        // Refuses a symlinked target; mkstemp 0600 temp + rename
        if (json) UNWritePrivateAtomic(cachePath, json);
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
    if (!map) {  // one-time init (CLI is single-threaded)
        map = UN_RETAIN(([NSDictionary dictionaryWithObjectsAndKeys:
            @"raku", @"perl6",
            @"raku", @"raku",
            @"raku", @"rakudo",
            @"perl", @"perl",
            @"python", @"python",
            @"python", @"python2",
            @"python", @"python3",
            @"python", @"pypy",
            @"python", @"pypy3",
            @"javascript", @"node",
            @"javascript", @"nodejs",
            @"typescript", @"tsx",
            @"typescript", @"ts-node",
            @"deno", @"deno",
            @"lumbda", @"lumbda",
            @"lumbda", @"lumbda-py",
            @"lumbda", @"lumbda-asm",
            @"powershell", @"pwsh",
            @"powershell", @"powershell",
            @"r", @"Rscript",
            @"erlang", @"escript",
            @"elixir", @"elixir",
            @"ruby", @"ruby",
            @"php", @"php",
            @"lua", @"lua",
            @"lua", @"luajit",
            @"bash", @"bash",
            @"bash", @"sh",
            @"tcl", @"tclsh",
            @"tcl", @"wish",
            @"scheme", @"guile",
            @"scheme", @"scheme",
            @"commonlisp", @"sbcl",
            @"commonlisp", @"clisp",
            @"clojure", @"clojure",
            @"clojure", @"bb",
            @"crystal", @"crystal",
            @"groovy", @"groovy",
            @"awk", @"awk",
            @"awk", @"gawk",
            @"awk", @"mawk",
            @"awk", @"nawk",
            @"julia", @"julia",
            @"dart", @"dart",
            @"kotlin", @"kotlin",
            @"prolog", @"swipl",
            @"forth", @"gforth",
            @"ocaml", @"ocaml",
            @"haskell", @"runhaskell",
            @"haskell", @"runghc",
            nil]));
    }
    NSString* lang = [map objectForKey:name];
    if (lang) return lang;
    NSUInteger len = [name length];
    NSUInteger stripped = len;
    while (stripped > 0) {
        unichar ch = [name characterAtIndex:stripped - 1];
        if (!((ch >= '0' && ch <= '9') || ch == '.' || ch == '-')) break;
        stripped--;
    }
    if (stripped == len || stripped == 0) return nil;
    return [map objectForKey:[name substringToIndex:stripped]];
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
    {
        NSEnumerator* partEnum = [parts objectEnumerator];
        NSString* part;
        while ((part = [partEnum nextObject]) != nil) {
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
    // Compound suffixes are checked before the single extension, and need
    // a stem before them ("x.deno.ts", not ".deno.ts" alone).
    NSString* base = [filename lastPathComponent];
    NSArray* compound = [NSArray arrayWithObjects:
        [NSArray arrayWithObjects:@".deno.ts", @"deno", nil],
        [NSArray arrayWithObjects:@".dotnet.cs", @"dotnet", nil],
        nil];
    for (NSArray* c in compound) {
        NSString* suffix = [c objectAtIndex:0];
        if ([base length] > [suffix length] && [base hasSuffix:suffix]) {
            return [c objectAtIndex:1];
        }
    }

    NSString* ext = [filename pathExtension];
    NSDictionary* langMap = UNGetExtMap();

    NSString* language = [langMap objectForKey:ext];
    if (language) {
        return language;
    }

    // Try reading shebang
    NSFileManager* fm = [NSFileManager defaultManager];
    if ([fm fileExistsAtPath:filename]) {
        NSString* content = [NSString stringWithContentsOfFile:filename encoding:NSUTF8StringEncoding error:NULL];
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
 *   NSLog(@"Output: %@", [result objectForKey:@"stdout"]);
 *
 *   // Or with explicit credentials:
 *   UNClient *client = [[UNClient alloc] initWithPublicKey:@"unsb-pk-..." secretKey:@"unsb-sk-..."];
 */
@interface UNClient : NSObject {
    NSString* _publicKey;
    NSString* _secretKey;
}

@property (nonatomic, readonly) NSString* publicKey;
@property (nonatomic, readonly) NSString* secretKey;

/**
 * Initialize client with automatic credential loading.
 * Loads from environment variables or ~/.unsandbox/accounts.csv
 */
- (id)init;

/**
 * Initialize client with explicit credentials.
 *
 * @param publicKey API public key (unsb-pk-...)
 * @param secretKey API secret key (unsb-sk-...)
 */
- (id)initWithPublicKey:(NSString*)publicKey secretKey:(NSString*)secretKey;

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

/**
 * Resize a service (PATCH /services/:id with {"vcpu": N}).
 *
 * @param serviceId Service ID to resize
 * @param vcpu Number of vCPUs (1-8); RAM is 2GB per vCPU
 * @return Response dictionary
 */
- (NSDictionary*)resizeService:(NSString*)serviceId vcpu:(int)vcpu;

/**
 * Redeploy a service (POST /services/:id/redeploy).
 *
 * @param serviceId Service ID to redeploy
 * @param bootstrap Optional new bootstrap command (or nil)
 * @return Response dictionary
 */
- (NSDictionary*)redeployService:(NSString*)serviceId bootstrap:(NSString*)bootstrap;

/**
 * Lock a service to prevent deletion (POST /services/:id/lock).
 *
 * @param serviceId Service ID to lock
 * @return Response dictionary
 */
- (NSDictionary*)serviceLock:(NSString*)serviceId;

/**
 * Unlock a service (POST /services/:id/unlock).
 *
 * @param serviceId Service ID to unlock
 * @return Response dictionary
 */
- (NSDictionary*)serviceUnlock:(NSString*)serviceId;

/**
 * Update custom domains for a service (PUT /services/:id/domains).
 *
 * @param serviceId Service ID
 * @param action One of @"custom_domains", @"add", or @"remove"
 * @param domains Array of domain strings
 * @return Response dictionary
 */
- (NSDictionary*)updateServiceDomains:(NSString*)serviceId action:(NSString*)action domains:(NSArray*)domains;

/**
 * Fork a running service into a new service (POST /services/:id/fork).
 */
- (NSDictionary*)serviceFork:(NSString*)serviceId;
- (NSDictionary*)serviceFork:(NSString*)serviceId
                        name:(NSString*)name
                       ports:(NSArray*)ports
                        vcpu:(NSNumber*)vcpu
                 networkMode:(NSString*)networkMode
                       start:(NSNumber*)start;

/**
 * Service cron operations (GET/PUT/DELETE /services/:id/cron).
 */
- (NSDictionary*)serviceCronGet:(NSString*)serviceId;
- (NSDictionary*)serviceCronSet:(NSString*)serviceId
                       schedule:(NSString*)schedule
                        command:(NSString*)command
                  maxUnattended:(NSNumber*)maxUnattended;
- (NSDictionary*)serviceCronSync:(NSString*)serviceId
                   maxUnattended:(NSNumber*)maxUnattended;
- (NSDictionary*)serviceCronClear:(NSString*)serviceId;

/**
 * Execute a shell command inside a running service (POST /services/:id/execute).
 * Polls GET /jobs/:id if the server returns HTTP 202 / job_id.
 *
 * @param serviceId Service ID
 * @param command Shell command to execute
 * @return Response dictionary (flattened if nested under "result")
 */
- (NSDictionary*)serviceExecute:(NSString*)serviceId command:(NSString*)command;

/**
 * Boost a session's resources (POST /sessions/:id/boost).
 *
 * @param sessionId Session ID to boost
 * @return Response dictionary
 */
- (NSDictionary*)sessionBoost:(NSString*)sessionId;

/**
 * Boost a session's resources with an optional vCPU count (1-8; 0 omits vcpu).
 *
 * @param sessionId Session ID to boost
 * @param vcpu Number of vCPUs (1-8) or 0 for server default
 * @return Response dictionary
 */
- (NSDictionary*)sessionBoost:(NSString*)sessionId vcpu:(int)vcpu;

/**
 * Unboost a session back to default resources (POST /sessions/:id/unboost).
 *
 * @param sessionId Session ID to unboost
 * @return Response dictionary
 */
- (NSDictionary*)sessionUnboost:(NSString*)sessionId;

/**
 * Execute a shell command inside a session (POST /sessions/:id/execute).
 * Polls GET /jobs/:job_id when the API returns 202 with a job_id.
 *
 * @param sessionId Session ID
 * @param command Shell command to execute
 * @return Response dictionary
 */
- (NSDictionary*)sessionExecute:(NSString*)sessionId command:(NSString*)command;

@end

@implementation UNClient

@synthesize publicKey = _publicKey;
@synthesize secretKey = _secretKey;

- (id)init {
    self = [super init];
    if (self) {
        NSString* pk = nil;
        NSString* sk = nil;
        NSError* error = nil;
        if (!UNGetCredentials(&pk, &sk, nil, nil, &error)) {
            UN_RELEASE(self);
            [[NSException exceptionWithName:@"UNAuthenticationError"
                                     reason:[error localizedDescription]
                                   userInfo:nil] raise];
            return nil;
        }
        _publicKey = [pk copy];
        _secretKey = [sk copy];
    }
    return self;
}

- (id)initWithPublicKey:(NSString*)publicKey secretKey:(NSString*)secretKey {
    self = [super init];
    if (self) {
        _publicKey = [publicKey copy];
        _secretKey = [secretKey copy];
    }
    return self;
}

#if !__has_feature(objc_arc)
- (void)dealloc {
    [_publicKey release];
    [_secretKey release];
    [super dealloc];
}
#endif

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
            return [NSDictionary dictionaryWithObjectsAndKeys:[error localizedDescription], @"error", nil];
        }
        bodyString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        [request setHTTPBody:jsonData];
    }

    // Generate timestamp and signature
    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    NSString* signature = UNComputeSignature(_secretKey, timestamp, method, endpoint, bodyString);

    // Set headers
    [request setValue:[NSString stringWithFormat:@"Bearer %@", _publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:signature forHTTPHeaderField:@"X-Signature"];
    [request setValue:@"application/json" forHTTPHeaderField:@"Content-Type"];

    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* responseData = UNSendSynchronousRequest(request, &response, &error);

    if (error) {
        return [NSDictionary dictionaryWithObjectsAndKeys:[error localizedDescription], @"error", nil];
    }

    if ([response statusCode] < 200 || [response statusCode] >= 300) {
        // Surfaces api_message, upgrade_url (402/403), retry_after_s (429)
        return UNErrorResult([response statusCode], responseData, response);
    }

    id parsed = [NSJSONSerialization JSONObjectWithData:responseData options:0 error:&error];
    if (error) {
        return [NSDictionary dictionaryWithObjectsAndKeys:[error localizedDescription], @"error", nil];
    }
    if ([parsed isKindOfClass:[NSArray class]]) {
        return [NSDictionary dictionaryWithObjectsAndKeys:parsed, @"items", nil];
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

    [request setValue:[NSString stringWithFormat:@"Bearer %@", _publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:signature forHTTPHeaderField:@"X-Signature"];
    [request setValue:@"text/plain" forHTTPHeaderField:@"Content-Type"];

    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* responseData = UNSendSynchronousRequest(request, &response, &error);

    if (error) {
        return [NSDictionary dictionaryWithObjectsAndKeys:[error localizedDescription] ?: @"Request failed", @"error", nil];
    }
    if ([response statusCode] < 200 || [response statusCode] >= 300) {
        return UNErrorResult([response statusCode], responseData, response);
    }

    NSDictionary* result = [NSJSONSerialization JSONObjectWithData:responseData options:0 error:&error];
    return result ?: [NSDictionary dictionary];
}

- (NSDictionary*)execute:(NSString*)language code:(NSString*)code {
    return [self execute:language code:code options:nil];
}

- (NSDictionary*)execute:(NSString*)language code:(NSString*)code options:(NSDictionary*)options {
    NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:[NSDictionary dictionaryWithObjectsAndKeys:
        language, @"language",
        code, @"code",
        [options objectForKey:@"network_mode"] ?: @"zerotrust", @"network_mode",
        [options objectForKey:@"ttl"] ?: [NSNumber numberWithInteger:UN_DEFAULT_TTL], @"ttl",
        [options objectForKey:@"vcpu"] ?: [NSNumber numberWithInt:1], @"vcpu",
        nil]];

    if ([options objectForKey:@"env"]) [payload setObject:[options objectForKey:@"env"] forKey:@"env"];
    if ([options objectForKey:@"input_files"]) [payload setObject:[options objectForKey:@"input_files"] forKey:@"input_files"];
    if ([[options objectForKey:@"return_artifact"] boolValue]) [payload setObject:[NSNumber numberWithBool:YES] forKey:@"return_artifact"];
    if ([options objectForKey:@"os"]) {
        NSString* osError = nil;
        NSString* os = UNNormalizeOS([options objectForKey:@"os"], &osError);
        if (!os) return [NSDictionary dictionaryWithObjectsAndKeys:osError, @"error", nil];
        [payload setObject:os forKey:@"os"];
    }

    NSDictionary* result = [self apiRequest:@"/execute" method:@"POST" data:payload];
    if (![result isKindOfClass:[NSDictionary class]]) return result;

    // POST /execute may answer 202 with only {job_id, status}: poll
    // GET /jobs/:id (bounded to 600s) until our job reaches a terminal state.
    id jobIdObj = [result objectForKey:@"job_id"];
    id statusObj = [result objectForKey:@"status"];
    NSString* initialStatus = [statusObj isKindOfClass:[NSString class]] ? statusObj : nil;
    BOOL nonTerminal = [initialStatus isEqualToString:@"pending"] ||
                       [initialStatus isEqualToString:@"running"] ||
                       [initialStatus isEqualToString:@"queued"];
    id stdoutObj = [result objectForKey:@"stdout"];
    BOOL noStdout = (stdoutObj == nil || stdoutObj == [NSNull null]);
    if ([jobIdObj isKindOfClass:[NSString class]] && ![result objectForKey:@"status_code"] &&
        (noStdout || nonTerminal)) {
        NSString* jobId = jobIdObj;
        NSSet* terminalStates = [NSSet setWithArray:[NSArray arrayWithObjects:@"completed", @"failed", @"timeout", @"cancelled", nil]];
        NSDate* deadline = [NSDate dateWithTimeIntervalSinceNow:600.0];
        int poll = 0;
        int rateLimitHits = 0;
        NSDictionary* jobResult = nil;
        while (YES) {
            if ([deadline timeIntervalSinceNow] <= 0) {
                fprintf(stderr, "Error: timed out waiting for job %s after 600 seconds\n", [jobId UTF8String]);
                return [NSDictionary dictionaryWithObjectsAndKeys:
                    [NSString stringWithFormat:@"Timed out waiting for job %@ after 600 seconds", jobId], @"error",
                    jobId, @"job_id", nil];
            }
            int delayIdx = MIN(poll, UN_POLL_DELAYS_COUNT - 1);
            usleep(UN_POLL_DELAYS[delayIdx] * 1000);
            poll++;
            NSDictionary* r = [self getJob:jobId];
            if ([[r objectForKey:@"rate_limited"] boolValue]) {
                if (++rateLimitHits > 10) return r;
                NSInteger secs = [r objectForKey:@"retry_after_s"] ? [[r objectForKey:@"retry_after_s"] integerValue]
                                                                   : (2L << MIN(rateLimitHits - 1, 5));
                sleep((unsigned)MIN(60L, MAX(1L, (long)secs)));
                continue;
            }
            rateLimitHits = 0;
            if ([r objectForKey:@"status_code"]) return r;  // non-429 HTTP error: report it
            id st = [r objectForKey:@"status"];
            if ([st isKindOfClass:[NSString class]] && [terminalStates containsObject:st]) {
                jobResult = r;
                break;
            }
        }
        result = jobResult;
    }

    // GET /jobs/:id nests program output under "result": lift it to the top.
    id topStdout = [result objectForKey:@"stdout"];
    id nested = [result objectForKey:@"result"];
    if ((topStdout == nil || topStdout == [NSNull null]) && [nested isKindOfClass:[NSDictionary class]]) {
        NSMutableDictionary* flat = [NSMutableDictionary dictionaryWithDictionary:result];
        for (id key in (NSDictionary*)nested) {
            if ([key isEqual:@"status"] && [flat objectForKey:@"status"]) continue;
            [flat setObject:[(NSDictionary*)nested objectForKey:key] forKey:key];
        }
        result = flat;
    }
    return result;
}

- (NSDictionary*)executeAsync:(NSString*)language code:(NSString*)code options:(NSDictionary*)options {
    NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:[NSDictionary dictionaryWithObjectsAndKeys:
        language, @"language",
        code, @"code",
        [options objectForKey:@"network_mode"] ?: @"zerotrust", @"network_mode",
        [options objectForKey:@"ttl"] ?: [NSNumber numberWithInteger:UN_DEFAULT_TTL], @"ttl",
        [options objectForKey:@"vcpu"] ?: [NSNumber numberWithInt:1], @"vcpu",
        nil]];

    if ([options objectForKey:@"env"]) [payload setObject:[options objectForKey:@"env"] forKey:@"env"];
    if ([options objectForKey:@"input_files"]) [payload setObject:[options objectForKey:@"input_files"] forKey:@"input_files"];
    if ([[options objectForKey:@"return_artifact"] boolValue]) [payload setObject:[NSNumber numberWithBool:YES] forKey:@"return_artifact"];
    if ([options objectForKey:@"os"]) {
        NSString* osError = nil;
        NSString* os = UNNormalizeOS([options objectForKey:@"os"], &osError);
        if (!os) return [NSDictionary dictionaryWithObjectsAndKeys:osError, @"error", nil];
        [payload setObject:os forKey:@"os"];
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
    NSDictionary* idError = UNPathIdError(jobId);
    if (idError) return idError;
    NSString* endpoint = [NSString stringWithFormat:@"/jobs/%@", jobId];
    return [self apiRequest:endpoint method:@"GET" data:nil];
}

- (NSDictionary*)wait:(NSString*)jobId {
    return [self wait:jobId maxPolls:100];
}

- (NSDictionary*)wait:(NSString*)jobId maxPolls:(int)maxPolls {
    NSDictionary* idError = UNPathIdError(jobId);
    if (idError) return idError;
    NSSet* terminalStates = [NSSet setWithArray:[NSArray arrayWithObjects:@"completed", @"failed", @"timeout", @"cancelled", nil]];

    int rateLimitHits = 0;
    {
        int i;
        for (i = 0; i < maxPolls; i++) {
            int delayIdx = MIN(i, UN_POLL_DELAYS_COUNT - 1);
            usleep(UN_POLL_DELAYS[delayIdx] * 1000);  // Convert ms to microseconds

            NSDictionary* result = [self getJob:jobId];
            if ([[result objectForKey:@"rate_limited"] boolValue]) {
                // 429: wait (Retry-After, else 2s doubling capped at 60s), max 10 in a row
                if (++rateLimitHits > 10) return result;
                NSInteger secs = [result objectForKey:@"retry_after_s"] ? [[result objectForKey:@"retry_after_s"] integerValue]
                                                          : (2L << MIN(rateLimitHits - 1, 5));
                sleep((unsigned)MIN(60L, MAX(1L, (long)secs)));
                continue;
            }
            rateLimitHits = 0;
            if ([result objectForKey:@"status_code"]) {
                return result;  // non-429 HTTP error: report it, don't spin
            }
            NSString* status = [result objectForKey:@"status"];

            if ([terminalStates containsObject:status]) {
                id nested = [result objectForKey:@"result"];
                if ([result objectForKey:@"stdout"] == nil && [nested isKindOfClass:[NSDictionary class]]) {
                    // Job payload nests stdout/stderr/exit_code/artifacts under "result":
                    // flatten it, keeping our top-level status/job_id authoritative.
                    // Autoreleased factory: correct under both ARC and MRC.
                    NSMutableDictionary* merged = [NSMutableDictionary dictionaryWithDictionary:result];
                    [merged addEntriesFromDictionary:(NSDictionary*)nested];
                    id topStatus = [result objectForKey:@"status"];
                    id topJobId = [result objectForKey:@"job_id"];
                    if (topStatus) [merged setObject:topStatus forKey:@"status"];
                    if (topJobId) [merged setObject:topJobId forKey:@"job_id"];
                    return merged;
                }
                return result;
            }
        }
    }

    return [NSDictionary dictionaryWithObjectsAndKeys:@"Max polls exceeded", @"error", jobId, @"job_id", nil];
}

- (NSDictionary*)cancelJob:(NSString*)jobId {
    NSDictionary* idError = UNPathIdError(jobId);
    if (idError) return idError;
    NSString* endpoint = [NSString stringWithFormat:@"/jobs/%@", jobId];
    return [self apiRequest:endpoint method:@"DELETE" data:nil];
}

- (NSArray*)listJobs {
    id result = [self apiRequest:@"/jobs" method:@"GET" data:nil];
    if ([result isKindOfClass:[NSArray class]]) return result;
    if ([result isKindOfClass:[NSDictionary class]]) {
        return [result objectForKey:@"jobs"] ?: [result objectForKey:@"items"] ?: [NSArray array];
    }
    return [NSArray array];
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
    if (result && ![result objectForKey:@"error"]) {
        UNWriteLanguagesCache(result);
    }

    return result;
}

- (NSDictionary*)resizeService:(NSString*)serviceId vcpu:(int)vcpu {
    NSDictionary* idError = UNPathIdError(serviceId);
    if (idError) return idError;
    if (vcpu < 1 || vcpu > 8) {
        return [NSDictionary dictionaryWithObjectsAndKeys:@"vcpu must be between 1 and 8", @"error", nil];
    }
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@", serviceId];
    NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:[NSNumber numberWithInt:vcpu], @"vcpu", nil];
    return [self apiRequest:endpoint method:@"PATCH" data:payload];
}

- (NSDictionary*)redeployService:(NSString*)serviceId bootstrap:(NSString*)bootstrap {
    NSDictionary* idError = UNPathIdError(serviceId);
    if (idError) return idError;
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/redeploy", serviceId];
    NSMutableDictionary* payload = [NSMutableDictionary dictionary];
    if (bootstrap) [payload setObject:bootstrap forKey:@"bootstrap"];
    return [self apiRequest:endpoint method:@"POST" data:payload];
}

- (NSDictionary*)serviceLock:(NSString*)serviceId {
    NSDictionary* idError = UNPathIdError(serviceId);
    if (idError) return idError;
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/lock", serviceId];
    return [self apiRequest:endpoint method:@"POST" data:[NSDictionary dictionary]];
}

- (NSDictionary*)serviceUnlock:(NSString*)serviceId {
    NSDictionary* idError = UNPathIdError(serviceId);
    if (idError) return idError;
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/unlock", serviceId];
    return [self apiRequest:endpoint method:@"POST" data:[NSDictionary dictionary]];
}

- (NSDictionary*)updateServiceDomains:(NSString*)serviceId action:(NSString*)action domains:(NSArray*)domains {
    NSDictionary* idError = UNPathIdError(serviceId);
    if (idError) return idError;
    if (!action || (![action isEqualToString:@"custom_domains"] &&
                    ![action isEqualToString:@"add"] &&
                    ![action isEqualToString:@"remove"])) {
        return [NSDictionary dictionaryWithObjectsAndKeys:
                @"invalid domain action (allowed: custom_domains, add, remove)", @"error", nil];
    }
    NSMutableArray* cleaned = [NSMutableArray array];
    if (domains) {
        NSEnumerator* dEnum = [domains objectEnumerator];
        id item;
        while ((item = [dEnum nextObject]) != nil) {
            if ([item isKindOfClass:[NSString class]]) {
                NSString* trimmed = [(NSString*)item stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceAndNewlineCharacterSet]];
                if ([trimmed length] > 0) [cleaned addObject:trimmed];
            }
        }
    }
    if (([action isEqualToString:@"add"] || [action isEqualToString:@"remove"]) && [cleaned count] == 0) {
        return [NSDictionary dictionaryWithObjectsAndKeys:
                @"domains must contain at least one domain", @"error", nil];
    }
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/domains", serviceId];
    NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:cleaned, action, nil];
    return [self apiRequest:endpoint method:@"PUT" data:payload];
}

static NSArray* UNParseStrictPorts(NSString* raw, NSString** errorOut) {
    NSCharacterSet* ws = [NSCharacterSet whitespaceAndNewlineCharacterSet];
    if (!raw || [[raw stringByTrimmingCharactersInSet:ws] length] == 0) {
        if (errorOut) {
            *errorOut = [NSString stringWithFormat:@"--ports must be comma-separated port numbers 1-65535 (got '%@')", raw ? raw : @""];
        }
        return nil;
    }
    NSArray* parts = [raw componentsSeparatedByString:@","];
    NSMutableArray* result = [NSMutableArray array];
    {
        NSUInteger i;
        for (i = 0; i < [parts count]; i++) {
            NSString* tok = [[parts objectAtIndex:i] stringByTrimmingCharactersInSet:ws];
            const char* s = [tok UTF8String];
            size_t len = s ? strlen(s) : 0;
            if (len == 0 || len > 5) {
                if (errorOut) {
                    *errorOut = [NSString stringWithFormat:@"--ports must be comma-separated port numbers 1-65535 (got '%@')", raw];
                }
                return nil;
            }
            size_t j;
            long val = 0;
            for (j = 0; j < len; j++) {
                if (s[j] < '0' || s[j] > '9') {
                    if (errorOut) {
                        *errorOut = [NSString stringWithFormat:@"--ports must be comma-separated port numbers 1-65535 (got '%@')", raw];
                    }
                    return nil;
                }
                val = val * 10 + (s[j] - '0');
            }
            if (val < 1 || val > 65535) {
                if (errorOut) {
                    *errorOut = [NSString stringWithFormat:@"--ports must be comma-separated port numbers 1-65535 (got '%@')", raw];
                }
                return nil;
            }
            [result addObject:[NSNumber numberWithInt:(int)val]];
        }
    }
    return result;
}

static NSMutableDictionary* UNBuildServiceForkBody(NSString* name, NSArray* ports, NSNumber* vcpu,
                                                   NSString* networkMode, NSNumber* start, NSString** errorOut) {
    if (vcpu) {
        int v = [vcpu intValue];
        if (v < 1 || v > 8) {
            if (errorOut) *errorOut = @"--vcpu must be between 1 and 8";
            return nil;
        }
    }
    if (networkMode) {
        if (![networkMode isEqualToString:@"zerotrust"] && ![networkMode isEqualToString:@"semitrusted"]) {
            if (errorOut) *errorOut = @"--network must be zerotrust or semitrusted";
            return nil;
        }
    }
    if (ports) {
        NSUInteger i;
        for (i = 0; i < [ports count]; i++) {
            int p = [[ports objectAtIndex:i] intValue];
            if (p < 1 || p > 65535) {
                if (errorOut) *errorOut = @"--ports must be comma-separated port numbers 1-65535";
                return nil;
            }
        }
    }
    NSMutableDictionary* body = [NSMutableDictionary dictionary];
    if (name && [name length] > 0) {
        [body setObject:name forKey:@"name"];
    }
    if (ports && [ports count] > 0) {
        [body setObject:ports forKey:@"ports"];
    }
    if (vcpu) {
        [body setObject:vcpu forKey:@"vcpu"];
    }
    if (networkMode && [networkMode length] > 0) {
        [body setObject:networkMode forKey:@"network_mode"];
    }
    if (start) {
        [body setObject:start forKey:@"start"];
    }
    return body;
}

- (NSDictionary*)serviceFork:(NSString*)serviceId {
    return [self serviceFork:serviceId name:nil ports:nil vcpu:nil networkMode:nil start:nil];
}

- (NSDictionary*)serviceFork:(NSString*)serviceId
                        name:(NSString*)name
                       ports:(NSArray*)ports
                        vcpu:(NSNumber*)vcpu
                 networkMode:(NSString*)networkMode
                       start:(NSNumber*)start {
    NSDictionary* idError = UNPathIdError(serviceId);
    if (idError) return idError;
    NSString* errMsg = nil;
    NSMutableDictionary* payload = UNBuildServiceForkBody(name, ports, vcpu, networkMode, start, &errMsg);
    if (!payload) {
        return [NSDictionary dictionaryWithObjectsAndKeys:
                errMsg ? errMsg : @"invalid fork options", @"error",
                [NSNumber numberWithBool:NO], @"success", nil];
    }
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/fork", serviceId];
    return [self apiRequest:endpoint method:@"POST" data:payload];
}

static NSNumber* UNParseStrictMaxUnattended(NSString* raw, NSString** errorOut) {
    NSCharacterSet* ws = [NSCharacterSet whitespaceAndNewlineCharacterSet];
    NSString* trimmed = raw ? [raw stringByTrimmingCharactersInSet:ws] : @"";
    const char* s = [trimmed UTF8String];
    size_t len = s ? strlen(s) : 0;
    if (len == 0 || len > 3) {
        if (errorOut) *errorOut = @"max_unattended must be an integer between 1 and 100";
        return nil;
    }
    long val = 0;
    size_t j;
    for (j = 0; j < len; j++) {
        if (s[j] < '0' || s[j] > '9') {
            if (errorOut) *errorOut = @"max_unattended must be an integer between 1 and 100";
            return nil;
        }
        val = val * 10 + (s[j] - '0');
    }
    if (val < 1 || val > 100) {
        if (errorOut) *errorOut = @"max_unattended must be an integer between 1 and 100";
        return nil;
    }
    return [NSNumber numberWithInt:(int)val];
}

static BOOL UNValidateMaxUnattendedNumber(NSNumber* maxUnattended, NSString** errorOut) {
    if (!maxUnattended) return YES;
    int v = [maxUnattended intValue];
    if (v < 1 || v > 100) {
        if (errorOut) *errorOut = @"max_unattended must be an integer between 1 and 100";
        return NO;
    }
    return YES;
}

static NSMutableDictionary* UNBuildServiceCronSetBody(NSString* schedule, NSString* command,
                                                      NSNumber* maxUnattended, NSString** errorOut) {
    NSCharacterSet* ws = [NSCharacterSet whitespaceAndNewlineCharacterSet];
    NSString* sTrim = schedule ? [schedule stringByTrimmingCharactersInSet:ws] : @"";
    NSString* cTrim = command ? [command stringByTrimmingCharactersInSet:ws] : @"";
    if ([sTrim length] == 0 || [cTrim length] == 0) {
        if (errorOut) *errorOut = @"Schedule and command are required";
        return nil;
    }
    if (!UNValidateMaxUnattendedNumber(maxUnattended, errorOut)) {
        return nil;
    }
    NSDictionary* entry = [NSDictionary dictionaryWithObjectsAndKeys:
                           schedule, @"schedule",
                           command, @"command", nil];
    NSArray* entries = [NSArray arrayWithObject:entry];
    NSMutableDictionary* body = [NSMutableDictionary dictionaryWithObjectsAndKeys:
                                 entries, @"entries", nil];
    if (maxUnattended) {
        [body setObject:maxUnattended forKey:@"max_unattended"];
    }
    return body;
}

static NSMutableDictionary* UNBuildServiceCronSyncBody(NSNumber* maxUnattended, NSString** errorOut) {
    if (!UNValidateMaxUnattendedNumber(maxUnattended, errorOut)) {
        return nil;
    }
    NSMutableDictionary* body = [NSMutableDictionary dictionaryWithObjectsAndKeys:
                                 [NSNumber numberWithBool:YES], @"sync_crontab", nil];
    if (maxUnattended) {
        [body setObject:maxUnattended forKey:@"max_unattended"];
    }
    return body;
}

- (NSDictionary*)serviceCronGet:(NSString*)serviceId {
    NSDictionary* idError = UNPathIdError(serviceId);
    if (idError) return idError;
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/cron", serviceId];
    return [self apiRequest:endpoint method:@"GET" data:nil];
}

- (NSDictionary*)serviceCronSet:(NSString*)serviceId
                       schedule:(NSString*)schedule
                        command:(NSString*)command
                  maxUnattended:(NSNumber*)maxUnattended {
    NSDictionary* idError = UNPathIdError(serviceId);
    if (idError) return idError;
    NSString* errMsg = nil;
    NSMutableDictionary* payload = UNBuildServiceCronSetBody(schedule, command, maxUnattended, &errMsg);
    if (!payload) {
        return [NSDictionary dictionaryWithObjectsAndKeys:
                errMsg ? errMsg : @"invalid cron options", @"error",
                [NSNumber numberWithBool:NO], @"success", nil];
    }
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/cron", serviceId];
    return [self apiRequest:endpoint method:@"PUT" data:payload];
}

- (NSDictionary*)serviceCronSync:(NSString*)serviceId
                   maxUnattended:(NSNumber*)maxUnattended {
    NSDictionary* idError = UNPathIdError(serviceId);
    if (idError) return idError;
    NSString* errMsg = nil;
    NSMutableDictionary* payload = UNBuildServiceCronSyncBody(maxUnattended, &errMsg);
    if (!payload) {
        return [NSDictionary dictionaryWithObjectsAndKeys:
                errMsg ? errMsg : @"invalid cron options", @"error",
                [NSNumber numberWithBool:NO], @"success", nil];
    }
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/cron", serviceId];
    return [self apiRequest:endpoint method:@"PUT" data:payload];
}

- (NSDictionary*)serviceCronClear:(NSString*)serviceId {
    NSDictionary* idError = UNPathIdError(serviceId);
    if (idError) return idError;
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/cron", serviceId];
    return [self apiRequest:endpoint method:@"DELETE" data:nil];
}

- (NSDictionary*)serviceExecute:(NSString*)serviceId command:(NSString*)command {
    NSDictionary* idError = UNPathIdError(serviceId);
    if (idError) return idError;
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/execute", serviceId];
    NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:command ?: @"", @"command", nil];
    NSDictionary* result = [self apiRequest:endpoint method:@"POST" data:payload];
    if (![result isKindOfClass:[NSDictionary class]]) return result;
    id jobIdObj = [result objectForKey:@"job_id"];
    id statusObj = [result objectForKey:@"status"];
    NSString* initialStatus = [statusObj isKindOfClass:[NSString class]] ? (NSString*)statusObj : nil;
    BOOL nonTerminal = [initialStatus isEqualToString:@"pending"] ||
                       [initialStatus isEqualToString:@"running"] ||
                       [initialStatus isEqualToString:@"queued"];
    id stdoutObj = [result objectForKey:@"stdout"];
    BOOL noStdout = (stdoutObj == nil || stdoutObj == [NSNull null]);
    if ([jobIdObj isKindOfClass:[NSString class]] && ![result objectForKey:@"status_code"] &&
        (noStdout || nonTerminal)) {
        return [self wait:(NSString*)jobIdObj maxPolls:300];
    }
    id nested = [result objectForKey:@"result"];
    if (noStdout && [nested isKindOfClass:[NSDictionary class]]) {
        NSMutableDictionary* merged = [NSMutableDictionary dictionaryWithDictionary:result];
        [merged addEntriesFromDictionary:(NSDictionary*)nested];
        id topStatus = [result objectForKey:@"status"];
        id topJobId = [result objectForKey:@"job_id"];
        if (topStatus) [merged setObject:topStatus forKey:@"status"];
        if (topJobId) [merged setObject:topJobId forKey:@"job_id"];
        return merged;
    }
    return result;
}

- (NSDictionary*)sessionBoost:(NSString*)sessionId {
    return [self sessionBoost:sessionId vcpu:0];
}

- (NSDictionary*)sessionBoost:(NSString*)sessionId vcpu:(int)vcpu {
    NSDictionary* idError = UNPathIdError(sessionId);
    if (idError) return idError;
    if (vcpu < 0 || vcpu > 8) {
        return [NSDictionary dictionaryWithObjectsAndKeys:@"vcpu must be between 1 and 8", @"error", nil];
    }
    NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@/boost", sessionId];
    NSMutableDictionary* payload = [NSMutableDictionary dictionary];
    if (vcpu > 0) [payload setObject:[NSNumber numberWithInt:vcpu] forKey:@"vcpu"];
    return [self apiRequest:endpoint method:@"POST" data:payload];
}

- (NSDictionary*)sessionUnboost:(NSString*)sessionId {
    NSDictionary* idError = UNPathIdError(sessionId);
    if (idError) return idError;
    NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@/unboost", sessionId];
    NSDictionary* payload = [NSDictionary dictionary];
    return [self apiRequest:endpoint method:@"POST" data:payload];
}

- (NSDictionary*)sessionExecute:(NSString*)sessionId command:(NSString*)command {
    NSDictionary* idError = UNPathIdError(sessionId);
    if (idError) return idError;
    NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@/execute", sessionId];
    NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:
        @"bash", @"language",
        command ?: @"", @"code",
        nil];
    NSDictionary* result = [self apiRequest:endpoint method:@"POST" data:payload];
    if (![result isKindOfClass:[NSDictionary class]]) return result;
    id jobIdObj = [result objectForKey:@"job_id"];
    id statusObj = [result objectForKey:@"status"];
    NSString* initialStatus = [statusObj isKindOfClass:[NSString class]] ? (NSString*)statusObj : nil;
    BOOL nonTerminal = [initialStatus isEqualToString:@"pending"] ||
                       [initialStatus isEqualToString:@"running"] ||
                       [initialStatus isEqualToString:@"queued"];
    id stdoutObj = [result objectForKey:@"stdout"];
    BOOL noStdout = (stdoutObj == nil || stdoutObj == [NSNull null]);
    if ([jobIdObj isKindOfClass:[NSString class]] && ![result objectForKey:@"status_code"] &&
        (noStdout || nonTerminal)) {
        return [self wait:(NSString*)jobIdObj maxPolls:300];
    }
    id nested = [result objectForKey:@"result"];
    if (noStdout && [nested isKindOfClass:[NSDictionary class]]) {
        NSMutableDictionary* merged = [NSMutableDictionary dictionaryWithDictionary:result];
        [merged addEntriesFromDictionary:(NSDictionary*)nested];
        id topStatus = [result objectForKey:@"status"];
        id topJobId = [result objectForKey:@"job_id"];
        if (topStatus) [merged setObject:topStatus forKey:@"status"];
        if (topJobId) [merged setObject:topJobId forKey:@"job_id"];
        return merged;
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
    UNClient* client = UN_AUTORELEASE([[UNClient alloc] init]);
    return [client execute:language code:code options:options];
}

/**
 * Execute code asynchronously (standalone function).
 */
NSDictionary* UNExecuteAsync(NSString* language, NSString* code, NSDictionary* options) {
    UNClient* client = UN_AUTORELEASE([[UNClient alloc] init]);
    return [client executeAsync:language code:code options:options];
}

/**
 * Execute with auto-detect (standalone function).
 */
NSDictionary* UNRun(NSString* code) {
    UNClient* client = UN_AUTORELEASE([[UNClient alloc] init]);
    return [client run:code];
}

/**
 * Execute async with auto-detect (standalone function).
 */
NSDictionary* UNRunAsync(NSString* code) {
    UNClient* client = UN_AUTORELEASE([[UNClient alloc] init]);
    return [client runAsync:code];
}

/**
 * Get job status (standalone function).
 */
NSDictionary* UNGetJob(NSString* jobId) {
    UNClient* client = UN_AUTORELEASE([[UNClient alloc] init]);
    return [client getJob:jobId];
}

/**
 * Wait for job completion (standalone function).
 */
NSDictionary* UNWait(NSString* jobId) {
    UNClient* client = UN_AUTORELEASE([[UNClient alloc] init]);
    return [client wait:jobId];
}

/**
 * Cancel a job (standalone function).
 */
NSDictionary* UNCancelJob(NSString* jobId) {
    UNClient* client = UN_AUTORELEASE([[UNClient alloc] init]);
    return [client cancelJob:jobId];
}

/**
 * List active jobs (standalone function).
 */
NSArray* UNListJobs(void) {
    UNClient* client = UN_AUTORELEASE([[UNClient alloc] init]);
    return [client listJobs];
}

/**
 * Get supported languages (standalone function).
 * Results are cached for 1 hour in ~/.unsandbox/languages.json
 */
NSDictionary* UNLanguages(void) {
    UNClient* client = UN_AUTORELEASE([[UNClient alloc] init]);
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
    NSString* challengeId = [responseData objectForKey:@"challenge_id"];

    // Never read an OTP from piped stdin: refuse rather than hang or
    // consume script input as the code.
    if (!isatty(STDIN_FILENO)) {
        fprintf(stderr, "%sError: sudo OTP required but stdin is not a terminal; re-run interactively%s\n",
                [RED UTF8String], [RESET UTF8String]);
        return NO;
    }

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

    [request setValue:[NSString stringWithFormat:@"Bearer %@", publicKey] forHTTPHeaderField:@"Authorization"];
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
            NSString* errMsg = UN_AUTORELEASE([[NSString alloc] initWithData:responseData2 encoding:NSUTF8StringEncoding]);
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
            return [NSDictionary dictionaryWithObjectsAndKeys:[error localizedDescription], @"error", nil];
        }
        bodyString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        [request setHTTPBody:jsonData];
    }

    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    NSString* signature = UNComputeSignature(secretKey, timestamp, method, endpoint, bodyString);

    [request setValue:[NSString stringWithFormat:@"Bearer %@", publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:signature forHTTPHeaderField:@"X-Signature"];
    [request setValue:@"application/json" forHTTPHeaderField:@"Content-Type"];

    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* responseData = UNSendSynchronousRequest(request, &response, &error);

    *outStatusCode = [response statusCode];

    if (error) {
        return [NSDictionary dictionaryWithObjectsAndKeys:[error localizedDescription], @"error", nil];
    }

    id parsed = responseData ? [NSJSONSerialization JSONObjectWithData:responseData options:0 error:NULL] : nil;
    NSDictionary* result = [parsed isKindOfClass:[NSDictionary class]] ? parsed : [NSDictionary dictionary];
    // Fold a numeric Retry-After header into the body so callers read one field
    NSString* retryHeader = UNRetryAfterHeader(response);
    NSInteger retry = UNExtractRetryAfter(retryHeader, nil);
    // HTTP Retry-After header always wins over a body retry_after_s
    if (retry >= 0) {
        NSMutableDictionary* m = UN_AUTORELEASE([result mutableCopy]);
        [m setObject:[NSNumber numberWithInteger:retry] forKey:@"retry_after_s"];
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
        bodyString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        [request setHTTPBody:jsonData];
    }

    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    NSString* signature = UNComputeSignature(secretKey, timestamp, method, endpoint, bodyString);

    [request setValue:[NSString stringWithFormat:@"Bearer %@", publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:signature forHTTPHeaderField:@"X-Signature"];
    [request setValue:@"application/json" forHTTPHeaderField:@"Content-Type"];

    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* responseData = UNSendSynchronousRequest(request, &response, &error);

    if (error || ([response statusCode] < 200 || [response statusCode] >= 300)) {
        if (UNPrintErrorHint([response statusCode], UNParseErrorBody(responseData),
                             UNRetryAfterHeader(response))) {
            exit(1);
        }
        fprintf(stderr, "%sError: HTTP %ld%s\n",
                [RED UTF8String], (long)[response statusCode], [RESET UTF8String]);
        if (responseData) {
            NSString* errMsg = UN_AUTORELEASE([[NSString alloc] initWithData:responseData encoding:NSUTF8StringEncoding]);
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

    [request setValue:[NSString stringWithFormat:@"Bearer %@", publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:signature forHTTPHeaderField:@"X-Signature"];
    [request setValue:@"text/plain" forHTTPHeaderField:@"Content-Type"];

    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* responseData = UNSendSynchronousRequest(request, &response, &error);

    if (error || ([response statusCode] < 200 || [response statusCode] >= 300)) {
        if (UNPrintErrorHint([response statusCode], UNParseErrorBody(responseData),
                             UNRetryAfterHeader(response))) {
            exit(1);
        }
        fprintf(stderr, "%sError: HTTP %ld%s\n",
                [RED UTF8String], (long)[response statusCode], [RESET UTF8String]);
        if (responseData) {
            NSString* errMsg = UN_AUTORELEASE([[NSString alloc] initWithData:responseData encoding:NSUTF8StringEncoding]);
            fprintf(stderr, "%s\n", [errMsg UTF8String]);
        }
        exit(1);
    }

    NSDictionary* result = [NSJSONSerialization JSONObjectWithData:responseData options:0 error:&error];
    return result;
}

NSString* buildEnvContent(NSArray* envVars, NSString* envFile) {
    NSMutableArray* lines = [NSMutableArray array];
    {
        NSEnumerator* varEnum = [envVars objectEnumerator];
        NSString* var;
        while ((var = [varEnum nextObject]) != nil) {
            [lines addObject:var];
        }
    }
    if (envFile && [[NSFileManager defaultManager] fileExistsAtPath:envFile]) {
        NSString* fileContent = [NSString stringWithContentsOfFile:envFile encoding:NSUTF8StringEncoding error:NULL];
        {
            NSEnumerator* lineEnum = [[fileContent componentsSeparatedByString:@"\n"] objectEnumerator];
            NSString* line;
            while ((line = [lineEnum nextObject]) != nil) {
                NSString* trimmed = [line stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceCharacterSet]];
                if ([trimmed length] == 0 || [trimmed hasPrefix:@"#"]) continue;
                [lines addObject:line];
            }
        }
    }
    return [lines componentsJoinedByString:@"\n"];
}

// Service vault functions
void serviceEnvStatus(NSString* serviceId, NSString* publicKey, NSString* secretKey) {
    UNRequirePathId(serviceId);
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/env", serviceId];
    NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
    NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
    NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
    printf("%s\n", [jsonString UTF8String]);
}

void serviceEnvSet(NSString* serviceId, NSString* content, NSString* publicKey, NSString* secretKey) {
    UNRequirePathId(serviceId);
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/env", serviceId];
    NSDictionary* result = apiRequestPutTextCLI(endpoint, content, publicKey, secretKey);
    NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
    NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
    printf("%s\n", [jsonString UTF8String]);
}

void serviceEnvExport(NSString* serviceId, NSString* publicKey, NSString* secretKey) {
    UNRequirePathId(serviceId);
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/env/export", serviceId];
    NSDictionary* result = apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
    if ([result objectForKey:@"env"]) {
        printf("%s", [[result objectForKey:@"env"] UTF8String]);
    }
}

void serviceEnvDelete(NSString* serviceId, NSString* publicKey, NSString* secretKey) {
    UNRequirePathId(serviceId);
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@/env", serviceId];
    apiRequestCLI(endpoint, @"DELETE", nil, publicKey, secretKey);
    printf("%sVault deleted for: %s%s\n", [GREEN UTF8String], [serviceId UTF8String], [RESET UTF8String]);
}

// ============================================================================
// CLI Commands
// ============================================================================

int UNParseVcpuCLI(NSString* flag, NSArray* args, NSUInteger* idx) {
    NSString* raw;
    const char* s;
    size_t j;
    size_t len;
    long val;

    if (*idx + 1 >= [args count]) {
        fprintf(stderr, "%sError: %s requires an integer between 1 and 8%s\n",
                [RED UTF8String], [flag UTF8String], [RESET UTF8String]);
        exit(1);
    }
    *idx = *idx + 1;
    raw = [args objectAtIndex:*idx];
    s = [raw UTF8String];
    len = s ? strlen(s) : 0;
    if (len == 0) {
        fprintf(stderr, "%sError: %s must be an integer between 1 and 8%s\n",
                [RED UTF8String], [flag UTF8String], [RESET UTF8String]);
        exit(1);
    }
    val = 0;
    for (j = 0; j < len; j++) {
        if (s[j] < '0' || s[j] > '9') {
            fprintf(stderr, "%sError: %s must be an integer between 1 and 8%s\n",
                    [RED UTF8String], [flag UTF8String], [RESET UTF8String]);
            exit(1);
        }
        if (val <= 8) {
            val = val * 10 + (long)(s[j] - '0');
        }
    }
    if (val < 1 || val > 8) {
        fprintf(stderr, "%sError: %s must be between 1 and 8%s\n",
                [RED UTF8String], [flag UTF8String], [RESET UTF8String]);
        exit(1);
    }
    return (int)val;
}

static NSInteger UNParseAccountIndex(NSString* raw) {
    const char* s;
    size_t j;
    size_t len;
    NSInteger val;
    NSInteger digit;

    s = raw ? [raw UTF8String] : NULL;
    len = s ? strlen(s) : 0;
    if (len == 0) {
        fprintf(stderr, "%sError: --account requires a non-negative integer%s\n",
                [RED UTF8String], [RESET UTF8String]);
        exit(1);
    }
    val = 0;
    for (j = 0; j < len; j++) {
        if (s[j] < '0' || s[j] > '9') {
            fprintf(stderr, "%sError: --account requires a non-negative integer, got: %s%s\n",
                    [RED UTF8String], s, [RESET UTF8String]);
            exit(1);
        }
        digit = (NSInteger)(s[j] - '0');
        if (val > (NSIntegerMax - digit) / 10) {
            fprintf(stderr, "%sError: --account requires a non-negative integer, got: %s%s\n",
                    [RED UTF8String], s, [RESET UTF8String]);
            exit(1);
        }
        val = val * 10 + digit;
    }
    return val;
}

static NSArray* UNBuildInputFilesCLI(NSArray* inputFiles, NSArray* inputFilesPath) {
    NSFileManager* fm = [NSFileManager defaultManager];
    NSMutableArray* files = [NSMutableArray array];
    {
        NSEnumerator* filepathEnum = [inputFiles objectEnumerator];
        NSString* filepath;
        while ((filepath = [filepathEnum nextObject]) != nil) {
            if (![fm fileExistsAtPath:filepath]) {
                fprintf(stderr, "%sError: Input file not found: %s%s\n",
                        [RED UTF8String], [filepath UTF8String], [RESET UTF8String]);
                exit(1);
            }
            NSData* content = [NSData dataWithContentsOfFile:filepath];
            NSString* b64Content = [content base64EncodedStringWithOptions:0];
            [files addObject:[NSDictionary dictionaryWithObjectsAndKeys:
                [filepath lastPathComponent], @"filename",
                b64Content, @"content",
                nil]];
        }
    }
    {
        NSEnumerator* filepathEnum = [inputFilesPath objectEnumerator];
        NSString* filepath;
        while ((filepath = [filepathEnum nextObject]) != nil) {
            if (![fm fileExistsAtPath:filepath]) {
                fprintf(stderr, "%sError: Input file not found: %s%s\n",
                        [RED UTF8String], [filepath UTF8String], [RESET UTF8String]);
                exit(1);
            }
            NSData* content = [NSData dataWithContentsOfFile:filepath];
            NSString* b64Content = [content base64EncodedStringWithOptions:0];
            [files addObject:[NSDictionary dictionaryWithObjectsAndKeys:
                filepath, @"filename",
                b64Content, @"content",
                nil]];
        }
    }
    return files;
}

void cmdExecute(NSArray* args) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);
    NSString* sourceFile = nil;
    NSMutableDictionary* envVars = [NSMutableDictionary dictionary];
    NSMutableArray* inputFiles = [NSMutableArray array];
    NSMutableArray* inputFilesPath = [NSMutableArray array];
    BOOL artifacts = NO;
    NSString* outputDir = @".";
    NSString* network = nil;
    int vcpu = 0;

    {
        NSUInteger i;
        for (i = 0; i < [args count]; i++) {
            NSString* arg = [args objectAtIndex:i];
            if (([arg isEqualToString:@"-e"] || [arg isEqualToString:@"--env"]) && i + 1 < [args count]) {
                NSArray* parts = [[args objectAtIndex:++i] componentsSeparatedByString:@"="];
                if ([parts count] >= 2) {
                    [envVars setObject:[[parts subarrayWithRange:NSMakeRange(1, [parts count] - 1)] componentsJoinedByString:@"="] forKey:[parts objectAtIndex:0]];
                }
            } else if ([arg isEqualToString:@"-f"] || [arg isEqualToString:@"--file"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: %s requires a file path%s\n", [RED UTF8String], [arg UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                [inputFiles addObject:[args objectAtIndex:++i]];
            } else if ([arg isEqualToString:@"-F"] || [arg isEqualToString:@"--file-path"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: %s requires a file path%s\n", [RED UTF8String], [arg UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                [inputFilesPath addObject:[args objectAtIndex:++i]];
            } else if ([arg isEqualToString:@"-a"] || [arg isEqualToString:@"--artifacts"]) {
                artifacts = YES;
            } else if ([arg isEqualToString:@"-o"] || [arg isEqualToString:@"--output"] || [arg isEqualToString:@"--output-dir"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "Error: %s requires a directory argument\n", [arg UTF8String]);
                    exit(2);
                }
                outputDir = [args objectAtIndex:++i];
                /* -o DIR implies -a: ask the API to return artifacts */
                artifacts = YES;
            } else if (([arg isEqualToString:@"-n"] || [arg isEqualToString:@"--network"]) && i + 1 < [args count]) {
                network = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"-v"] || [arg isEqualToString:@"--vcpu"]) {
                vcpu = UNParseVcpuCLI(arg, args, &i);
            } else if (![arg hasPrefix:@"-"]) {
                sourceFile = arg;
            }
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

    NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:[NSDictionary dictionaryWithObjectsAndKeys:
        language, @"language",
        code, @"code",
        nil]];

    if ([envVars count] > 0) {
        [payload setObject:envVars forKey:@"env"];
    }

    if ([inputFiles count] > 0 || [inputFilesPath count] > 0) {
        [payload setObject:UNBuildInputFilesCLI(inputFiles, inputFilesPath) forKey:@"input_files"];
    }

    if (artifacts) [payload setObject:[NSNumber numberWithBool:YES] forKey:@"return_artifact"];
    if (network) [payload setObject:network forKey:@"network_mode"];
    if (g_targetOS) [payload setObject:g_targetOS forKey:@"os"];
    if (vcpu > 0) [payload setObject:[NSNumber numberWithInt:vcpu] forKey:@"vcpu"];

    NSDictionary* result = apiRequestCLI(@"/execute", @"POST", payload, publicKey, secretKey);

    /* HTTP 202 answers with only a job_id: poll GET /jobs/:id (600s deadline) */
    if ([result objectForKey:@"stdout"] == nil && [[result objectForKey:@"job_id"] isKindOfClass:[NSString class]]) {
        NSString* jobId = [result objectForKey:@"job_id"];
        NSSet* terminalStates = [NSSet setWithArray:[NSArray arrayWithObjects:@"completed", @"failed", @"timeout", @"cancelled", nil]];
        NSDate* started = [NSDate date];
        int pollCount = 0;
        if (UNPathIdError(jobId)) {
            fprintf(stderr, "%sError: invalid job_id from API%s\n", [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        while (1) {
            NSDictionary* job;
            id status;
            if ([[NSDate date] timeIntervalSinceDate:started] >= 600.0) {
                fprintf(stderr, "%sError: job %s did not finish within 600s%s\n", [RED UTF8String], [jobId UTF8String], [RESET UTF8String]);
                exit(1);
            }
            usleep(UN_POLL_DELAYS[MIN(pollCount, UN_POLL_DELAYS_COUNT - 1)] * 1000);
            pollCount++;
            job = apiRequestCLI([NSString stringWithFormat:@"/jobs/%@", jobId], @"GET", nil, publicKey, secretKey);
            status = [job objectForKey:@"status"];
            if ([status isKindOfClass:[NSString class]] && [terminalStates containsObject:status]) {
                result = job;
                break;
            }
        }
    }
    /* Merge a nested "result" object up to top level when "stdout" is absent */
    if ([result objectForKey:@"stdout"] == nil && [[result objectForKey:@"result"] isKindOfClass:[NSDictionary class]]) {
        NSMutableDictionary* merged = [NSMutableDictionary dictionaryWithDictionary:result];
        [merged addEntriesFromDictionary:[result objectForKey:@"result"]];
        result = merged;
    }

    NSString* stdoutText = [result objectForKey:@"stdout"] ?: @"";
    NSString* stderrText = [result objectForKey:@"stderr"] ?: @"";

    if ([stdoutText length] > 0) {
        printf("%s%s%s", [BLUE UTF8String], [stdoutText UTF8String], [RESET UTF8String]);
    }
    if ([stderrText length] > 0) {
        fprintf(stderr, "%s%s%s", [RED UTF8String], [stderrText UTF8String], [RESET UTF8String]);
    }

    if (artifacts && [result objectForKey:@"artifacts"]) {
        [fm createDirectoryAtPath:outputDir withIntermediateDirectories:YES attributes:nil error:NULL];
        {
            NSEnumerator* artifactEnum = [[result objectForKey:@"artifacts"] objectEnumerator];
            NSDictionary* artifact;
            while ((artifact = [artifactEnum nextObject]) != nil) {
                id filename = [artifact objectForKey:@"filename"];
                NSString* b64Content = [artifact objectForKey:@"content_base64"];
                NSData* content;
                NSString* path;
                if (!UNIsSafeArtifactFilename(filename)) {
                    fprintf(stderr, "%sError: refusing unsafe artifact filename '%s'%s\n", [RED UTF8String],
                            [filename isKindOfClass:[NSString class]] ? [filename UTF8String] : "(null)",
                            [RESET UTF8String]);
                    exit(1);
                }
                content = UN_AUTORELEASE([[NSData alloc] initWithBase64EncodedString:b64Content options:0]);
                if (content == nil) {
                    fprintf(stderr, "%sError: invalid base64 content for artifact '%s'%s\n", [RED UTF8String],
                            [filename UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                /* filename is a validated basename, so our path stays inside outputDir */
                path = [outputDir stringByAppendingPathComponent:filename];
                /* Refuse symlinks; mkstemp temp + rename, owner-only rwx (0700) */
                if (!UNWritePrivateAtomicData(path, content, 0700)) {
                    fprintf(stderr, "%sError: could not write artifact %s (symlink or unwritable)%s\n",
                            [RED UTF8String], [path UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                fprintf(stderr, "%sSaved: %s%s\n", [GREEN UTF8String], [path UTF8String], [RESET UTF8String]);
            }
        }
    }

    {
        int exitCode = 0;
        id ecVal = [result objectForKey:@"exit_code"];
        id finalSt = [result objectForKey:@"status"];
        if ([ecVal respondsToSelector:@selector(intValue)]) {
            exitCode = [ecVal intValue];
        }
        if (exitCode == 0 && [finalSt isKindOfClass:[NSString class]] &&
            ([(NSString*)finalSt isEqualToString:@"failed"] ||
             [(NSString*)finalSt isEqualToString:@"timeout"] ||
             [(NSString*)finalSt isEqualToString:@"cancelled"])) {
            exitCode = 1;
        }
        /* Clamp non-zero exit codes into 1..255 so they never wrap to 0 */
        if (exitCode != 0 && (exitCode < 1 || exitCode > 255)) exitCode = exitCode < 0 ? 1 : 255;
        exit(exitCode);
    }
}

void cmdSession(NSArray* args) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);
    BOOL listMode = NO;
    NSString* killId = nil;
    NSString* freezeId = nil;
    NSString* unfreezeId = nil;
    NSString* boostId = nil;
    NSString* unboostId = nil;
    NSString* executeId = nil;
    NSString* executeCmd = nil;
    NSString* snapshotId = nil;
    NSString* snapshotName = nil;
    BOOL hot = NO;
    NSString* shell = nil;
    BOOL tmux = NO;
    BOOL screen = NO;
    NSString* network = nil;
    int vcpu = 0;
    NSMutableArray* inputFiles = [NSMutableArray array];
    NSMutableArray* inputFilesPath = [NSMutableArray array];

    {
        NSUInteger i;
        for (i = 0; i < [args count]; i++) {
            NSString* arg = [args objectAtIndex:i];
            if ([arg isEqualToString:@"--list"]) {
                listMode = YES;
            } else if ([arg isEqualToString:@"--kill"] && i + 1 < [args count]) {
                killId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--freeze"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: --freeze requires a session ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                freezeId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--unfreeze"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: --unfreeze requires a session ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                unfreezeId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--boost"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: --boost requires a session ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                boostId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--unboost"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: --unboost requires a session ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                unboostId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--execute"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: --execute requires ID and CMD%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                executeId = [args objectAtIndex:++i];
                if ([executeId isEqualToString:@"--command"]) {
                    fprintf(stderr, "%sError: --execute requires ID and CMD%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                if (i + 1 < [args count]) {
                    NSString* nextArg = [args objectAtIndex:i + 1];
                    if ([nextArg isEqualToString:@"--command"]) {
                        i++;
                        if (i + 1 >= [args count]) {
                            fprintf(stderr, "%sError: --command requires a value%s\n", [RED UTF8String], [RESET UTF8String]);
                            exit(1);
                        }
                        executeCmd = [args objectAtIndex:++i];
                    } else if (![nextArg hasPrefix:@"-"]) {
                        executeCmd = [args objectAtIndex:++i];
                    }
                }
            } else if ([arg isEqualToString:@"--command"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: --command requires a value%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                executeCmd = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--snapshot"] && i + 1 < [args count]) {
                snapshotId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--snapshot-name"] && i + 1 < [args count]) {
                snapshotName = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--hot"]) {
                hot = YES;
            } else if ([arg isEqualToString:@"--shell"] && i + 1 < [args count]) {
                shell = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--tmux"]) {
                tmux = YES;
            } else if ([arg isEqualToString:@"--screen"]) {
                screen = YES;
            } else if ([arg isEqualToString:@"-f"] || [arg isEqualToString:@"--file"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: %s requires a file path%s\n", [RED UTF8String], [arg UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                [inputFiles addObject:[args objectAtIndex:++i]];
            } else if ([arg isEqualToString:@"-F"] || [arg isEqualToString:@"--file-path"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: %s requires a file path%s\n", [RED UTF8String], [arg UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                [inputFilesPath addObject:[args objectAtIndex:++i]];
            } else if (([arg isEqualToString:@"-n"] || [arg isEqualToString:@"--network"]) && i + 1 < [args count]) {
                network = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"-v"] || [arg isEqualToString:@"--vcpu"]) {
                vcpu = UNParseVcpuCLI(arg, args, &i);
            }
        }
    }

    if (listMode) {
        NSDictionary* result = apiRequestCLI(@"/sessions", @"GET", nil, publicKey, secretKey);
        NSArray* sessions = [result objectForKey:@"sessions"];
        if ([sessions count] == 0) {
            printf("No active sessions\n");
        } else {
            printf("%-40s %-10s %-10s %s\n", "ID", "Shell", "Status", "Created");
            {
                NSEnumerator* sEnum = [sessions objectEnumerator];
                NSDictionary* s;
                while ((s = [sEnum nextObject]) != nil) {
                    printf("%-40s %-10s %-10s %s\n",
                           [[s objectForKey:@"id"] UTF8String],
                           [[s objectForKey:@"shell"] UTF8String],
                           [[s objectForKey:@"status"] UTF8String],
                           [[s objectForKey:@"created_at"] UTF8String]);
                }
            }
        }
        return;
    }

    if (killId) {
        UNRequirePathId(killId);
        NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@", killId];
        NSInteger statusCode = 0;
        NSDictionary* response = apiRequestWithStatusCLI(endpoint, @"DELETE", nil, publicKey, secretKey, &statusCode);

        if (statusCode == 428) {
            if (handleSudoChallenge(response, @"DELETE", endpoint, nil, publicKey, secretKey)) {
                printf("%sSession terminated: %s%s\n", [GREEN UTF8String], [killId UTF8String], [RESET UTF8String]);
            } else {
                exit(1);
            }
        } else if (statusCode >= 200 && statusCode < 300) {
            printf("%sSession terminated: %s%s\n", [GREEN UTF8String], [killId UTF8String], [RESET UTF8String]);
        } else {
            if (!UNPrintErrorHint(statusCode, response, nil)) {
                fprintf(stderr, "%sError: HTTP %ld%s\n", [RED UTF8String], (long)statusCode, [RESET UTF8String]);
            }
            exit(1);
        }
        return;
    }

    if (freezeId) {
        UNRequirePathId(freezeId);
        NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@/freeze", freezeId];
        apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
        printf("%sSession frozen: %s%s\n", [GREEN UTF8String], [freezeId UTF8String], [RESET UTF8String]);
        return;
    }

    if (unfreezeId) {
        UNRequirePathId(unfreezeId);
        NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@/unfreeze", unfreezeId];
        apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
        printf("%sSession unfreezing: %s%s\n", [GREEN UTF8String], [unfreezeId UTF8String], [RESET UTF8String]);
        return;
    }

    if (boostId) {
        UNRequirePathId(boostId);
        NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@/boost", boostId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (vcpu > 0) {
            if (vcpu > 8) {
                fprintf(stderr, "%sError: vcpu must be between 1 and 8%s\n", [RED UTF8String], [RESET UTF8String]);
                exit(1);
            }
            [payload setObject:[NSNumber numberWithInt:vcpu] forKey:@"vcpu"];
        }
        apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        printf("%sSession boosted: %s%s\n", [GREEN UTF8String], [boostId UTF8String], [RESET UTF8String]);
        return;
    }

    if (unboostId) {
        UNRequirePathId(unboostId);
        NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@/unboost", unboostId];
        apiRequestCLI(endpoint, @"POST", [NSDictionary dictionary], publicKey, secretKey);
        printf("%sSession unboosted: %s%s\n", [GREEN UTF8String], [unboostId UTF8String], [RESET UTF8String]);
        return;
    }

    if (executeId) {
        if (!executeCmd || [executeCmd length] == 0) {
            fprintf(stderr, "%sError: --execute requires ID and CMD%s\n", [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        UNRequirePathId(executeId);
        NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@/execute", executeId];
        NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:
            @"bash", @"language",
            executeCmd, @"code",
            nil];
        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        id jobIdObj = [result objectForKey:@"job_id"];
        id statusObj = [result objectForKey:@"status"];
        NSString* initialStatus = [statusObj isKindOfClass:[NSString class]] ? (NSString*)statusObj : nil;
        BOOL nonTerminal = [initialStatus isEqualToString:@"pending"] ||
                           [initialStatus isEqualToString:@"running"] ||
                           [initialStatus isEqualToString:@"queued"];
        id stdoutObj = [result objectForKey:@"stdout"];
        BOOL noStdout = (stdoutObj == nil || stdoutObj == [NSNull null]);
        if ([jobIdObj isKindOfClass:[NSString class]] && (noStdout || nonTerminal)) {
            NSString* jobId = (NSString*)jobIdObj;
            NSSet* terminalStates = [NSSet setWithArray:[NSArray arrayWithObjects:@"completed", @"failed", @"timeout", @"cancelled", nil]];
            NSDate* started = [NSDate date];
            int pollCount = 0;
            if (UNPathIdError(jobId)) {
                fprintf(stderr, "%sError: invalid job_id from API%s\n", [RED UTF8String], [RESET UTF8String]);
                exit(1);
            }
            while (1) {
                NSDictionary* job;
                id st;
                if ([[NSDate date] timeIntervalSinceDate:started] >= 600.0) {
                    fprintf(stderr, "%sError: job %s did not finish within 600s%s\n", [RED UTF8String], [jobId UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                usleep(UN_POLL_DELAYS[MIN(pollCount, UN_POLL_DELAYS_COUNT - 1)] * 1000);
                pollCount++;
                job = apiRequestCLI([NSString stringWithFormat:@"/jobs/%@", jobId], @"GET", nil, publicKey, secretKey);
                st = [job objectForKey:@"status"];
                if ([st isKindOfClass:[NSString class]] && [terminalStates containsObject:st]) {
                    result = job;
                    break;
                }
            }
        }
        /* Merge nested "result" object up to top level while keeping top-level status */
        if (([result objectForKey:@"stdout"] == nil || [result objectForKey:@"stdout"] == [NSNull null]) &&
            [[result objectForKey:@"result"] isKindOfClass:[NSDictionary class]]) {
            NSMutableDictionary* merged = [NSMutableDictionary dictionaryWithDictionary:result];
            [merged addEntriesFromDictionary:(NSDictionary*)[result objectForKey:@"result"]];
            id topStatus = [result objectForKey:@"status"];
            if (topStatus) [merged setObject:topStatus forKey:@"status"];
            result = merged;
        }
        {
            id outVal = [result objectForKey:@"stdout"];
            id errVal = [result objectForKey:@"stderr"];
            if ([outVal isKindOfClass:[NSString class]] && [(NSString*)outVal length] > 0) {
                printf("%s", [(NSString*)outVal UTF8String]);
            }
            if ([errVal isKindOfClass:[NSString class]] && [(NSString*)errVal length] > 0) {
                fprintf(stderr, "%s", [(NSString*)errVal UTF8String]);
            }
        }
        {
            int exitCode = 0;
            id ecVal = [result objectForKey:@"exit_code"];
            if ([ecVal respondsToSelector:@selector(intValue)]) {
                exitCode = [ecVal intValue];
            }
            id finalSt = [result objectForKey:@"status"];
            if (exitCode == 0 && [finalSt isKindOfClass:[NSString class]] &&
                ([(NSString*)finalSt isEqualToString:@"failed"] ||
                 [(NSString*)finalSt isEqualToString:@"timeout"] ||
                 [(NSString*)finalSt isEqualToString:@"cancelled"])) {
                exitCode = 1;
            }
            if (exitCode != 0 && (exitCode < 1 || exitCode > 255)) exitCode = 1;
            exit(exitCode);
        }
    }

    if (snapshotId) {
        UNRequirePathId(snapshotId);
        NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@/snapshot", snapshotId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (snapshotName) [payload setObject:snapshotName forKey:@"name"];
        if (hot) [payload setObject:[NSNumber numberWithBool:YES] forKey:@"hot"];

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%sSnapshot created%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:[NSDictionary dictionaryWithObjectsAndKeys:
        shell ?: @"bash", @"shell",
        nil]];
    if (network) [payload setObject:network forKey:@"network_mode"];
    if (g_targetOS) [payload setObject:g_targetOS forKey:@"os"];
    if (vcpu > 0) [payload setObject:[NSNumber numberWithInt:vcpu] forKey:@"vcpu"];
    if (tmux) {
        [payload setObject:@"tmux" forKey:@"multiplexer"];
    } else if (screen) {
        [payload setObject:@"screen" forKey:@"multiplexer"];
    }

    if ([inputFiles count] > 0 || [inputFilesPath count] > 0) {
        [payload setObject:UNBuildInputFilesCLI(inputFiles, inputFilesPath) forKey:@"input_files"];
    }

    printf("%sCreating session...%s\n", [YELLOW UTF8String], [RESET UTF8String]);
    NSDictionary* result = apiRequestCLI(@"/sessions", @"POST", payload, publicKey, secretKey);
    // POST /sessions returns session_id; fall back to id
    NSString* sessionId = [result objectForKey:@"session_id"] ?: [result objectForKey:@"id"];
    printf("%sSession created: %s%s\n", [GREEN UTF8String], [sessionId UTF8String], [RESET UTF8String]);
    printf("%s(Interactive sessions require WebSocket - use un2 for full support)%s\n",
           [YELLOW UTF8String], [RESET UTF8String]);
}

/**
 * Set unfreeze_on_demand flag for a service.
 */
void setServiceUnfreezeOnDemand(NSString* serviceId, BOOL enabled, NSString* publicKey, NSString* secretKey) {
    UNRequirePathId(serviceId);
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@", serviceId];
    NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:[NSNumber numberWithBool:enabled], @"unfreeze_on_demand", nil];
    apiRequestCLI(endpoint, @"PATCH", payload, publicKey, secretKey);
}

/**
 * Set show_freeze_page flag for a service.
 */
void setServiceShowFreezePage(NSString* serviceId, BOOL enabled, NSString* publicKey, NSString* secretKey) {
    UNRequirePathId(serviceId);
    NSString* endpoint = [NSString stringWithFormat:@"/services/%@", serviceId];
    NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:[NSNumber numberWithBool:enabled], @"show_freeze_page", nil];
    apiRequestCLI(endpoint, @"PATCH", payload, publicKey, secretKey);
}

void cmdService(NSArray* args) {
    NSString* publicKey = nil;
    NSString* secretKey = nil;
    BOOL listMode = NO;
    NSString* infoId = nil;
    NSString* logsId = nil;
    NSString* tailId = nil;
    NSString* sleepId = nil;
    NSString* wakeId = nil;
    NSString* destroyId = nil;
    NSString* lockId = nil;
    NSString* unlockId = nil;
    NSString* addDomainId = nil;
    NSString* removeDomainId = nil;
    NSString* setDomainsId = nil;
    NSString* resizeId = nil;
    NSString* redeployId = nil;
    NSString* snapshotId = nil;
    NSString* snapshotName = nil;
    BOOL hot = NO;
    NSString* executeId = nil;
    NSString* executeCmd = nil;
    NSString* dumpBootstrapId = nil;
    NSString* dumpFile = nil;
    NSString* name = nil;
    NSString* ports = nil;
    NSString* domains = nil;
    NSString* type = nil;
    NSString* bootstrap = nil;
    NSString* bootstrapFile = nil;
    NSString* network = nil;
    int vcpu = 0;
    BOOL unfreezeOnDemand = NO;
    NSString* setUnfreezeOnDemandId = nil;
    BOOL setUnfreezeOnDemandEnabled = NO;
    NSString* showFreezePageId = nil;
    BOOL showFreezePageEnabled = NO;
    NSString* forkId = nil;
    BOOL noStart = NO;
    NSString* cronId = nil;
    NSString* cronSetId = nil;
    NSString* cronSetSchedule = nil;
    NSString* cronSetCommand = nil;
    NSString* cronSyncId = nil;
    NSString* cronClearId = nil;
    NSString* maxUnattendedArg = nil;
    BOOL jsonOut = NO;
    BOOL portsSpecified = NO;
    BOOL networkSpecified = NO;
    NSMutableArray* inputFiles = [NSMutableArray array];
    NSMutableArray* inputFilesPath = [NSMutableArray array];
    NSMutableArray* envVars = [NSMutableArray array];
    NSString* envFile = nil;

    // Check for 'env' subcommand first
    if ([args count] >= 1 && [[args objectAtIndex:0] isEqualToString:@"env"]) {
        if ([args count] < 3) {
            fprintf(stderr, "Usage: un.m service env <status|set|export|delete> <service_id> [options]\n");
            exit(1);
        }
        UNGetApiKeysCLI(&publicKey, &secretKey);
        NSString* envAction = [args objectAtIndex:1];
        NSString* envTarget = [args objectAtIndex:2];

        {
            NSUInteger i;
            for (i = 3; i < [args count]; i++) {
                NSString* arg = [args objectAtIndex:i];
                if (([arg isEqualToString:@"-e"] || [arg isEqualToString:@"--env"]) && i + 1 < [args count]) {
                    [envVars addObject:[args objectAtIndex:++i]];
                } else if ([arg isEqualToString:@"--env-file"] && i + 1 < [args count]) {
                    envFile = [args objectAtIndex:++i];
                }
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

    {
        NSUInteger i;
        for (i = 0; i < [args count]; i++) {
            NSString* arg = [args objectAtIndex:i];
            if ([arg isEqualToString:@"--list"]) {
                listMode = YES;
            } else if ([arg isEqualToString:@"--info"] && i + 1 < [args count]) {
                infoId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--logs"] && i + 1 < [args count]) {
                logsId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--tail"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0) {
                    fprintf(stderr, "%sError: --tail requires ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                tailId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--freeze"] && i + 1 < [args count]) {
                sleepId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--unfreeze"] && i + 1 < [args count]) {
                wakeId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--destroy"] && i + 1 < [args count]) {
                destroyId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--lock"] && i + 1 < [args count]) {
                lockId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--unlock"] && i + 1 < [args count]) {
                unlockId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--add-domain"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0) {
                    fprintf(stderr, "%sError: --add-domain requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                addDomainId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--remove-domain"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0) {
                    fprintf(stderr, "%sError: --remove-domain requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                removeDomainId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--set-domains"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0) {
                    fprintf(stderr, "%sError: --set-domains requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                setDomainsId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--resize"] && i + 1 < [args count]) {
                resizeId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--redeploy"] && i + 1 < [args count]) {
                redeployId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--snapshot"] && i + 1 < [args count]) {
                snapshotId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--snapshot-name"] && i + 1 < [args count]) {
                snapshotName = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--hot"]) {
                hot = YES;
            } else if ([arg isEqualToString:@"--execute"]) {
                if (i + 2 >= [args count]) {
                    fprintf(stderr, "%sError: --execute requires ID and CMD%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                executeId = [args objectAtIndex:++i];
                executeCmd = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--dump-bootstrap"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0) {
                    fprintf(stderr, "%sError: --dump-bootstrap requires ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                dumpBootstrapId = [args objectAtIndex:++i];
                if (i + 1 < [args count] && ![[args objectAtIndex:i + 1] hasPrefix:@"-"]) {
                    NSString* posFile = [args objectAtIndex:++i];
                    if (!dumpFile) {
                        dumpFile = posFile;
                    }
                }
            } else if ([arg isEqualToString:@"--dump-file"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0) {
                    fprintf(stderr, "%sError: --dump-file requires FILE%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                dumpFile = [args objectAtIndex:++i];
            } else if ([arg hasPrefix:@"--dump-file="]) {
                NSString* val = [arg substringFromIndex:[@"--dump-file=" length]];
                if ([val length] == 0) {
                    fprintf(stderr, "%sError: --dump-file requires FILE%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                dumpFile = val;
            } else if ([arg isEqualToString:@"--name"] && i + 1 < [args count]) {
                name = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--ports"]) {
                portsSpecified = YES;
                if (i + 1 < [args count]) {
                    ports = [args objectAtIndex:++i];
                } else {
                    ports = @"";
                }
            } else if ([arg hasPrefix:@"--ports="]) {
                portsSpecified = YES;
                ports = [arg substringFromIndex:[@"--ports=" length]];
            } else if ([arg isEqualToString:@"--fork"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0 || [[args objectAtIndex:i + 1] hasPrefix:@"-"]) {
                    fprintf(stderr, "%sError: --fork requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                forkId = [args objectAtIndex:++i];
            } else if ([arg hasPrefix:@"--fork="]) {
                NSString* val = [arg substringFromIndex:[@"--fork=" length]];
                if ([val length] == 0) {
                    fprintf(stderr, "%sError: --fork requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                forkId = val;
            } else if ([arg isEqualToString:@"--no-start"]) {
                noStart = YES;
            } else if ([arg isEqualToString:@"--cron"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0 || [[args objectAtIndex:i + 1] hasPrefix:@"-"]) {
                    fprintf(stderr, "%sError: --cron requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                cronId = [args objectAtIndex:++i];
            } else if ([arg hasPrefix:@"--cron="]) {
                NSString* val = [arg substringFromIndex:[@"--cron=" length]];
                if ([val length] == 0) {
                    fprintf(stderr, "%sError: --cron requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                cronId = val;
            } else if ([arg isEqualToString:@"--cron-set"]) {
                if (i + 3 >= [args count] || [[args objectAtIndex:i + 1] length] == 0 || [[args objectAtIndex:i + 1] hasPrefix:@"-"]) {
                    fprintf(stderr, "%sError: --cron-set requires ID, SCHEDULE, and COMMAND%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                cronSetId = [args objectAtIndex:++i];
                cronSetSchedule = [args objectAtIndex:++i];
                cronSetCommand = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--cron-sync"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0 || [[args objectAtIndex:i + 1] hasPrefix:@"-"]) {
                    fprintf(stderr, "%sError: --cron-sync requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                cronSyncId = [args objectAtIndex:++i];
            } else if ([arg hasPrefix:@"--cron-sync="]) {
                NSString* val = [arg substringFromIndex:[@"--cron-sync=" length]];
                if ([val length] == 0) {
                    fprintf(stderr, "%sError: --cron-sync requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                cronSyncId = val;
            } else if ([arg isEqualToString:@"--cron-clear"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0 || [[args objectAtIndex:i + 1] hasPrefix:@"-"]) {
                    fprintf(stderr, "%sError: --cron-clear requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                cronClearId = [args objectAtIndex:++i];
            } else if ([arg hasPrefix:@"--cron-clear="]) {
                NSString* val = [arg substringFromIndex:[@"--cron-clear=" length]];
                if ([val length] == 0) {
                    fprintf(stderr, "%sError: --cron-clear requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                cronClearId = val;
            } else if ([arg isEqualToString:@"--max-unattended"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0) {
                    fprintf(stderr, "%sError: --max-unattended requires an integer between 1 and 100%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                maxUnattendedArg = [args objectAtIndex:++i];
            } else if ([arg hasPrefix:@"--max-unattended="]) {
                NSString* val = [arg substringFromIndex:[@"--max-unattended=" length]];
                if ([val length] == 0) {
                    fprintf(stderr, "%sError: --max-unattended requires an integer between 1 and 100%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                maxUnattendedArg = val;
            } else if ([arg isEqualToString:@"--json"]) {
                jsonOut = YES;
            } else if ([arg isEqualToString:@"--domains"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: --domains requires a value%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                domains = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--type"] && i + 1 < [args count]) {
                type = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--bootstrap"] && i + 1 < [args count]) {
                bootstrap = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--bootstrap-file"] && i + 1 < [args count]) {
                bootstrapFile = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"-f"] || [arg isEqualToString:@"--file"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: %s requires a file path%s\n", [RED UTF8String], [arg UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                [inputFiles addObject:[args objectAtIndex:++i]];
            } else if ([arg isEqualToString:@"-F"] || [arg isEqualToString:@"--file-path"]) {
                if (i + 1 >= [args count]) {
                    fprintf(stderr, "%sError: %s requires a file path%s\n", [RED UTF8String], [arg UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                [inputFilesPath addObject:[args objectAtIndex:++i]];
            } else if (([arg isEqualToString:@"-e"] || [arg isEqualToString:@"--env"]) && i + 1 < [args count]) {
                [envVars addObject:[args objectAtIndex:++i]];
            } else if ([arg isEqualToString:@"--env-file"] && i + 1 < [args count]) {
                envFile = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"-n"] || [arg isEqualToString:@"--network"]) {
                networkSpecified = YES;
                if (i + 1 < [args count]) {
                    network = [args objectAtIndex:++i];
                } else {
                    network = @"";
                }
            } else if ([arg hasPrefix:@"--network="]) {
                networkSpecified = YES;
                network = [arg substringFromIndex:[@"--network=" length]];
            } else if ([arg isEqualToString:@"-v"] || [arg isEqualToString:@"--vcpu"]) {
                vcpu = UNParseVcpuCLI(arg, args, &i);
            } else if ([arg hasPrefix:@"--vcpu="]) {
                NSString* rawV = [arg substringFromIndex:[@"--vcpu=" length]];
                NSArray* tmpArgs = [NSArray arrayWithObjects:@"--vcpu", rawV, nil];
                NSUInteger tmpIdx = 0;
                vcpu = UNParseVcpuCLI(@"--vcpu", tmpArgs, &tmpIdx);
            } else if ([arg isEqualToString:@"--unfreeze-on-demand"]) {
                unfreezeOnDemand = YES;
            } else if ([arg isEqualToString:@"--set-unfreeze-on-demand"]) {
                if (i + 2 >= [args count]) {
                    fprintf(stderr, "%sError: --set-unfreeze-on-demand requires <service_id> <true|false>%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                setUnfreezeOnDemandId = [args objectAtIndex:++i];
                NSString* enabledStr = [args objectAtIndex:++i];
                if ([setUnfreezeOnDemandId length] == 0 || [setUnfreezeOnDemandId hasPrefix:@"-"] || [enabledStr length] == 0) {
                    fprintf(stderr, "%sError: --set-unfreeze-on-demand requires <service_id> <true|false>%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                NSString* lower = [enabledStr lowercaseString];
                if ([lower isEqualToString:@"true"] || [lower isEqualToString:@"1"]) {
                    setUnfreezeOnDemandEnabled = YES;
                } else if ([lower isEqualToString:@"false"] || [lower isEqualToString:@"0"]) {
                    setUnfreezeOnDemandEnabled = NO;
                } else {
                    fprintf(stderr, "%sError: --set-unfreeze-on-demand requires true or false, got: %s%s\n",
                            [RED UTF8String], [enabledStr UTF8String], [RESET UTF8String]);
                    exit(1);
                }
            } else if ([arg isEqualToString:@"--auto-unfreeze"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0 || [[args objectAtIndex:i + 1] hasPrefix:@"-"]) {
                    fprintf(stderr, "%sError: --auto-unfreeze requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                setUnfreezeOnDemandId = [args objectAtIndex:++i];
                setUnfreezeOnDemandEnabled = YES;
            } else if ([arg isEqualToString:@"--no-auto-unfreeze"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0 || [[args objectAtIndex:i + 1] hasPrefix:@"-"]) {
                    fprintf(stderr, "%sError: --no-auto-unfreeze requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                setUnfreezeOnDemandId = [args objectAtIndex:++i];
                setUnfreezeOnDemandEnabled = NO;
            } else if ([arg isEqualToString:@"--show-freeze-page"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0 || [[args objectAtIndex:i + 1] hasPrefix:@"-"]) {
                    fprintf(stderr, "%sError: --show-freeze-page requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                showFreezePageId = [args objectAtIndex:++i];
                showFreezePageEnabled = YES;
            } else if ([arg isEqualToString:@"--no-show-freeze-page"]) {
                if (i + 1 >= [args count] || [[args objectAtIndex:i + 1] length] == 0 || [[args objectAtIndex:i + 1] hasPrefix:@"-"]) {
                    fprintf(stderr, "%sError: --no-show-freeze-page requires a service ID%s\n", [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                showFreezePageId = [args objectAtIndex:++i];
                showFreezePageEnabled = NO;
            }
        }
    }

    {
        int forkCronCount = 0;
        if (forkId) forkCronCount++;
        if (cronId) forkCronCount++;
        if (cronSetId) forkCronCount++;
        if (cronSyncId) forkCronCount++;
        if (cronClearId) forkCronCount++;
        if (forkCronCount > 1) {
            fprintf(stderr, "%sError: --fork, --cron, --cron-set, --cron-sync, and --cron-clear are mutually exclusive%s\n",
                    [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
    }

    NSNumber* parsedMaxUnattended = nil;
    if (maxUnattendedArg) {
        if (!cronSetId && !cronSyncId) {
            fprintf(stderr, "%sError: --max-unattended applies only to --cron-set or --cron-sync%s\n",
                    [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        NSString* muErr = nil;
        parsedMaxUnattended = UNParseStrictMaxUnattended(maxUnattendedArg, &muErr);
        if (!parsedMaxUnattended) {
            fprintf(stderr, "%sError: %s%s\n", [RED UTF8String], [muErr UTF8String], [RESET UTF8String]);
            exit(1);
        }
    }

    if (noStart && !forkId) {
        fprintf(stderr, "%sError: --no-start applies to --fork%s\n", [RED UTF8String], [RESET UTF8String]);
        exit(1);
    }

    NSMutableDictionary* cronPayload = nil;
    if (cronId || cronSetId || cronSyncId || cronClearId) {
        NSString* targetCronId = cronId ? cronId : (cronSetId ? cronSetId : (cronSyncId ? cronSyncId : cronClearId));
        UNRequirePathId(targetCronId);
        NSString* cronErr = nil;
        if (cronSetId) {
            cronPayload = UNBuildServiceCronSetBody(cronSetSchedule, cronSetCommand, parsedMaxUnattended, &cronErr);
            if (!cronPayload) {
                fprintf(stderr, "%sError: %s%s\n", [RED UTF8String], [cronErr UTF8String], [RESET UTF8String]);
                exit(1);
            }
        } else if (cronSyncId) {
            cronPayload = UNBuildServiceCronSyncBody(parsedMaxUnattended, &cronErr);
            if (!cronPayload) {
                fprintf(stderr, "%sError: %s%s\n", [RED UTF8String], [cronErr UTF8String], [RESET UTF8String]);
                exit(1);
            }
        }
    }

    NSMutableDictionary* forkPayload = nil;
    if (forkId) {
        UNRequirePathId(forkId);
        NSString* errMsg = nil;
        NSArray* parsedPorts = nil;
        if (portsSpecified || ports) {
            parsedPorts = UNParseStrictPorts(ports, &errMsg);
            if (!parsedPorts) {
                fprintf(stderr, "%sError: %s%s\n", [RED UTF8String], [errMsg UTF8String], [RESET UTF8String]);
                exit(1);
            }
        }
        NSNumber* vcpuNum = (vcpu > 0) ? [NSNumber numberWithInt:vcpu] : nil;
        NSString* netArg = networkSpecified ? (network ? network : @"") : nil;
        NSNumber* startNum = noStart ? [NSNumber numberWithBool:NO] : nil;
        forkPayload = UNBuildServiceForkBody(name, parsedPorts, vcpuNum, netArg, startNum, &errMsg);
        if (!forkPayload) {
            fprintf(stderr, "%sError: %s%s\n", [RED UTF8String], [errMsg UTF8String], [RESET UTF8String]);
            exit(1);
        }
    }

    UNGetApiKeysCLI(&publicKey, &secretKey);

    if (cronId || cronSetId || cronSyncId || cronClearId) {
        NSString* targetCronId = cronId ? cronId : (cronSetId ? cronSetId : (cronSyncId ? cronSyncId : cronClearId));
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/cron", targetCronId];
        NSDictionary* result = nil;
        const char* heading = "Service cron";
        if (cronId) {
            result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
            heading = "Service cron";
        } else if (cronSetId) {
            result = apiRequestCLI(endpoint, @"PUT", cronPayload, publicKey, secretKey);
            heading = "Service cron updated";
        } else if (cronSyncId) {
            result = apiRequestCLI(endpoint, @"PUT", cronPayload, publicKey, secretKey);
            heading = "Service cron synced";
        } else {
            result = apiRequestCLI(endpoint, @"DELETE", nil, publicKey, secretKey);
            heading = "Service cron cleared";
        }
        if (jsonOut) {
            NSError* jErr = nil;
            NSData* jsonData = result ? [NSJSONSerialization dataWithJSONObject:result options:0 error:&jErr] : nil;
            if (jsonData) {
                NSString* jsonStr = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
                printf("%s\n", [jsonStr UTF8String]);
            } else {
                printf("{}\n");
            }
            return;
        }
        printf("%s%s%s\n", [GREEN UTF8String], heading, [RESET UTF8String]);
        if ([result isKindOfClass:[NSDictionary class]]) {
            id sidObj = [result objectForKey:@"service_id"];
            if (!sidObj) sidObj = [result objectForKey:@"id"];
            if (sidObj && sidObj != [NSNull null]) {
                printf("Service ID: %s\n", [[sidObj description] UTF8String]);
            }
            id entriesObj = [result objectForKey:@"entries"];
            if ([entriesObj isKindOfClass:[NSArray class]]) {
                NSArray* entriesArr = (NSArray*)entriesObj;
                if ([entriesArr count] == 0) {
                    printf("Entries: (none)\n");
                } else {
                    printf("Entries (%lu):\n", (unsigned long)[entriesArr count]);
                    NSEnumerator* entryEnum = [entriesArr objectEnumerator];
                    id item;
                    while ((item = [entryEnum nextObject]) != nil) {
                        if ([item isKindOfClass:[NSDictionary class]]) {
                            NSDictionary* d = (NSDictionary*)item;
                            id sched = [d objectForKey:@"schedule"];
                            id cmd = [d objectForKey:@"command"];
                            printf("  %s  %s\n",
                                   sched ? [[sched description] UTF8String] : "",
                                   cmd ? [[cmd description] UTF8String] : "");
                        } else {
                            printf("  %s\n", [[item description] UTF8String]);
                        }
                    }
                }
            }
            id nrObj = [result objectForKey:@"next_run"];
            if (nrObj && nrObj != [NSNull null]) printf("Next run: %s\n", [[nrObj description] UTF8String]);
            id urObj = [result objectForKey:@"unattended_runs"];
            if (urObj && urObj != [NSNull null]) printf("Unattended runs: %s\n", [[urObj description] UTF8String]);
            id muObj = [result objectForKey:@"max_unattended"];
            if (muObj && muObj != [NSNull null]) printf("Max unattended: %s\n", [[muObj description] UTF8String]);
            id pObj = [result objectForKey:@"paused"];
            if (pObj && pObj != [NSNull null]) printf("Paused: %s\n", [[pObj description] UTF8String]);
            id stObj = [result objectForKey:@"status"];
            if (stObj && stObj != [NSNull null]) printf("Status: %s\n", [[stObj description] UTF8String]);
            id msgObj = [result objectForKey:@"message"];
            if (msgObj && msgObj != [NSNull null]) printf("Message: %s\n", [[msgObj description] UTF8String]);
        }
        return;
    }

    if (forkId) {
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/fork", forkId];
        NSDictionary* result = apiRequestCLI(endpoint, @"POST", forkPayload, publicKey, secretKey);
        if (jsonOut) {
            NSError* jErr = nil;
            NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:0 error:&jErr];
            if (jsonData) {
                NSString* jsonStr = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
                printf("%s\n", [jsonStr UTF8String]);
            } else {
                printf("{}\n");
            }
            return;
        }
        id nested = [result objectForKey:@"service"];
        NSDictionary* svc = [nested isKindOfClass:[NSDictionary class]] ? (NSDictionary*)nested : result;
        printf("%sService forked%s\n", [GREEN UTF8String], [RESET UTF8String]);
        id sidObj = [svc objectForKey:@"id"];
        if (![sidObj isKindOfClass:[NSString class]] || [(NSString*)sidObj length] == 0) {
            sidObj = [svc objectForKey:@"service_id"];
        }
        if ([sidObj isKindOfClass:[NSString class]] && [(NSString*)sidObj length] > 0) {
            printf("Service ID: %s\n", [(NSString*)sidObj UTF8String]);
        }
        id fnameObj = [svc objectForKey:@"name"];
        if ([fnameObj isKindOfClass:[NSString class]] && [(NSString*)fnameObj length] > 0) {
            printf("Name: %s\n", [(NSString*)fnameObj UTF8String]);
        }
        id fromObj = [svc objectForKey:@"forked_from"];
        if (![fromObj isKindOfClass:[NSString class]] || [(NSString*)fromObj length] == 0) {
            fromObj = [result objectForKey:@"forked_from"];
        }
        NSString* fromStr = ([fromObj isKindOfClass:[NSString class]] && [(NSString*)fromObj length] > 0)
            ? (NSString*)fromObj : forkId;
        printf("Forked from: %s\n", [fromStr UTF8String]);
        id stObj = [svc objectForKey:@"state"];
        if (![stObj isKindOfClass:[NSString class]] || [(NSString*)stObj length] == 0) {
            stObj = [svc objectForKey:@"status"];
        }
        if ([stObj isKindOfClass:[NSString class]] && [(NSString*)stObj length] > 0) {
            printf("State: %s\n", [(NSString*)stObj UTF8String]);
        }
        id urlObj = [svc objectForKey:@"url"];
        if ([urlObj isKindOfClass:[NSString class]] && [(NSString*)urlObj length] > 0) {
            printf("URL: %s\n", [(NSString*)urlObj UTF8String]);
        }
        id msObj = [svc objectForKey:@"fork_ms"];
        if (!msObj || msObj == [NSNull null]) {
            msObj = [result objectForKey:@"fork_ms"];
        }
        if (msObj && msObj != [NSNull null]) {
            printf("Fork time: %s ms\n", [[msObj description] UTF8String]);
        }
        return;
    }

    if (setUnfreezeOnDemandId) {
        setServiceUnfreezeOnDemand(setUnfreezeOnDemandId, setUnfreezeOnDemandEnabled, publicKey, secretKey);
        NSString* status = setUnfreezeOnDemandEnabled ? @"enabled" : @"disabled";
        printf("%sUnfreeze-on-demand %s for service: %s%s\n",
               [GREEN UTF8String], [status UTF8String], [setUnfreezeOnDemandId UTF8String], [RESET UTF8String]);
        return;
    }

    if (showFreezePageId) {
        setServiceShowFreezePage(showFreezePageId, showFreezePageEnabled, publicKey, secretKey);
        NSString* status = showFreezePageEnabled ? @"enabled" : @"disabled";
        printf("%sShow-freeze-page %s for service: %s%s\n",
               [GREEN UTF8String], [status UTF8String], [showFreezePageId UTF8String], [RESET UTF8String]);
        return;
    }

    if (listMode) {
        NSDictionary* result = apiRequestCLI(@"/services", @"GET", nil, publicKey, secretKey);
        NSArray* services = [result objectForKey:@"services"];
        if ([services count] == 0) {
            printf("No services\n");
        } else {
            printf("%-20s %-15s %-10s %-15s %s\n", "ID", "Name", "Status", "Ports", "Domains");
            {
                NSEnumerator* sEnum = [services objectEnumerator];
                NSDictionary* s;
                while ((s = [sEnum nextObject]) != nil) {
                    NSArray* portArray = [s objectForKey:@"ports"];
                    // Prefer custom_domains; fall back to legacy domains
                    id customDomains = [s objectForKey:@"custom_domains"];
                    NSArray* domainArray = ([customDomains isKindOfClass:[NSArray class]] && [(NSArray*)customDomains count] > 0)
                        ? (NSArray*)customDomains : nil;
                    if (!domainArray) {
                        id legacyDomains = [s objectForKey:@"domains"];
                        domainArray = [legacyDomains isKindOfClass:[NSArray class]] ? (NSArray*)legacyDomains : nil;
                    }
                    NSString* portStr = [portArray componentsJoinedByString:@","];
                    NSString* domainStr = [domainArray componentsJoinedByString:@","];
                    printf("%-20s %-15s %-10s %-15s %s\n",
                           [[s objectForKey:@"id"] UTF8String],
                           [[s objectForKey:@"name"] UTF8String],
                           [[s objectForKey:@"status"] UTF8String],
                           [portStr UTF8String],
                           [domainStr UTF8String]);
                }
            }
        }
        return;
    }

    if (infoId) {
        UNRequirePathId(infoId);
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@", infoId];
        NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (logsId) {
        UNRequirePathId(logsId);
        // all=true returns the full log; HMAC signs the path without "?query".
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/logs?all=true", logsId];
        NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
        id logObj = [result objectForKey:@"log"];
        if (![logObj isKindOfClass:[NSString class]]) logObj = [result objectForKey:@"logs"];
        NSString* logText = [logObj isKindOfClass:[NSString class]] ? logObj : @"";
        printf("%s", [logText UTF8String]);
        return;
    }

    if (tailId) {
        UNRequirePathId(tailId);
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/logs", tailId];
        NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
        id logObj = [result objectForKey:@"log"];
        if (![logObj isKindOfClass:[NSString class]]) logObj = [result objectForKey:@"logs"];
        NSString* logText = [logObj isKindOfClass:[NSString class]] ? logObj : @"";
        printf("%s", [logText UTF8String]);
        return;
    }

    if (sleepId) {
        UNRequirePathId(sleepId);
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/freeze", sleepId];
        apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
        printf("%sService frozen: %s%s\n", [GREEN UTF8String], [sleepId UTF8String], [RESET UTF8String]);
        return;
    }

    if (wakeId) {
        UNRequirePathId(wakeId);
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/unfreeze", wakeId];
        apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
        printf("%sService unfreezing: %s%s\n", [GREEN UTF8String], [wakeId UTF8String], [RESET UTF8String]);
        return;
    }

    if (destroyId) {
        UNRequirePathId(destroyId);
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

    if (lockId) {
        UNRequirePathId(lockId);
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/lock", lockId];
        apiRequestCLI(endpoint, @"POST", [NSDictionary dictionary], publicKey, secretKey);
        printf("%sService locked: %s%s\n", [GREEN UTF8String], [lockId UTF8String], [RESET UTF8String]);
        return;
    }

    if (unlockId) {
        UNRequirePathId(unlockId);
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/unlock", unlockId];
        NSInteger statusCode = 0;
        NSDictionary* response = apiRequestWithStatusCLI(endpoint, @"POST", [NSDictionary dictionary], publicKey, secretKey, &statusCode);

        if (statusCode == 428) {
            if (handleSudoChallenge(response, @"POST", endpoint, @"{}", publicKey, secretKey)) {
                printf("%sService unlocked: %s%s\n", [GREEN UTF8String], [unlockId UTF8String], [RESET UTF8String]);
            } else {
                exit(1);
            }
        } else if (statusCode >= 200 && statusCode < 300) {
            printf("%sService unlocked: %s%s\n", [GREEN UTF8String], [unlockId UTF8String], [RESET UTF8String]);
        } else {
            if (!UNPrintErrorHint(statusCode, response, nil)) {
                fprintf(stderr, "%sError: HTTP %ld%s\n", [RED UTF8String], (long)statusCode, [RESET UTF8String]);
            }
            exit(1);
        }
        return;
    }

    if (addDomainId || removeDomainId || setDomainsId) {
        NSString* targetId = addDomainId ? addDomainId : (removeDomainId ? removeDomainId : setDomainsId);
        NSString* action = addDomainId ? @"add" : (removeDomainId ? @"remove" : @"custom_domains");
        NSString* flagName = addDomainId ? @"--add-domain" : (removeDomainId ? @"--remove-domain" : @"--set-domains");
        UNRequirePathId(targetId);
        if (!domains) {
            fprintf(stderr, "%sError: --domains required with %s%s\n",
                    [RED UTF8String], [flagName UTF8String], [RESET UTF8String]);
            exit(1);
        }
        NSMutableArray* domainList = [NSMutableArray array];
        {
            NSEnumerator* dEnum = [[domains componentsSeparatedByString:@","] objectEnumerator];
            NSString* d;
            while ((d = [dEnum nextObject]) != nil) {
                NSString* t = [d stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceAndNewlineCharacterSet]];
                if ([t length] > 0) [domainList addObject:t];
            }
        }
        if (([action isEqualToString:@"add"] || [action isEqualToString:@"remove"]) && [domainList count] == 0) {
            fprintf(stderr, "%sError: --domains must contain at least one domain with %s%s\n",
                    [RED UTF8String], [flagName UTF8String], [RESET UTF8String]);
            exit(1);
        }
        {
            NSString* endpoint = [NSString stringWithFormat:@"/services/%@/domains", targetId];
            NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:domainList, action, nil];
            NSDictionary* result = apiRequestCLI(endpoint, @"PUT", payload, publicKey, secretKey);
            NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
            NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
            printf("%s\n", [jsonString UTF8String]);
        }
        return;
    }

    if (resizeId) {
        UNRequirePathId(resizeId);
        if (vcpu < 1 || vcpu > 8) {
            fprintf(stderr, "%sError: --resize requires --vcpu N (1-8)%s\n", [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@", resizeId];
        NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:[NSNumber numberWithInt:vcpu], @"vcpu", nil];
        apiRequestCLI(endpoint, @"PATCH", payload, publicKey, secretKey);
        printf("%sService resized to %d vCPU, %d GB RAM%s\n",
               [GREEN UTF8String], vcpu, vcpu * 2, [RESET UTF8String]);
        return;
    }

    if (redeployId) {
        UNRequirePathId(redeployId);
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/redeploy", redeployId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (bootstrap) [payload setObject:bootstrap forKey:@"bootstrap"];
        if (bootstrapFile) {
            NSString* content = [NSString stringWithContentsOfFile:bootstrapFile encoding:NSUTF8StringEncoding error:NULL];
            if (!content) {
                fprintf(stderr, "%sError: Bootstrap file not found: %s%s\n",
                        [RED UTF8String], [bootstrapFile UTF8String], [RESET UTF8String]);
                exit(1);
            }
            [payload setObject:content forKey:@"bootstrap_content"];
        }
        if ([inputFiles count] > 0 || [inputFilesPath count] > 0) {
            [payload setObject:UNBuildInputFilesCLI(inputFiles, inputFilesPath) forKey:@"input_files"];
        }
        apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        printf("%sService redeployed: %s%s\n", [GREEN UTF8String], [redeployId UTF8String], [RESET UTF8String]);
        return;
    }

    if (snapshotId) {
        UNRequirePathId(snapshotId);
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/snapshot", snapshotId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (snapshotName) [payload setObject:snapshotName forKey:@"name"];
        if (hot) [payload setObject:[NSNumber numberWithBool:YES] forKey:@"hot"];

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%sSnapshot created%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (executeId) {
        UNRequirePathId(executeId);
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/execute", executeId];
        NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:executeCmd ?: @"", @"command", nil];
        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        id jobIdObj = [result objectForKey:@"job_id"];
        id statusObj = [result objectForKey:@"status"];
        NSString* initialStatus = [statusObj isKindOfClass:[NSString class]] ? (NSString*)statusObj : nil;
        BOOL nonTerminal = [initialStatus isEqualToString:@"pending"] ||
                           [initialStatus isEqualToString:@"running"] ||
                           [initialStatus isEqualToString:@"queued"];
        id stdoutObj = [result objectForKey:@"stdout"];
        BOOL noStdout = (stdoutObj == nil || stdoutObj == [NSNull null]);
        if ([jobIdObj isKindOfClass:[NSString class]] && (noStdout || nonTerminal)) {
            NSString* jobId = (NSString*)jobIdObj;
            NSSet* terminalStates = [NSSet setWithArray:[NSArray arrayWithObjects:@"completed", @"failed", @"timeout", @"cancelled", nil]];
            NSDate* started = [NSDate date];
            int pollCount = 0;
            if (UNPathIdError(jobId)) {
                fprintf(stderr, "%sError: invalid job_id from API%s\n", [RED UTF8String], [RESET UTF8String]);
                exit(1);
            }
            while (1) {
                NSDictionary* job;
                id st;
                if ([[NSDate date] timeIntervalSinceDate:started] >= 600.0) {
                    fprintf(stderr, "%sError: job %s did not finish within 600s%s\n", [RED UTF8String], [jobId UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                usleep(UN_POLL_DELAYS[MIN(pollCount, UN_POLL_DELAYS_COUNT - 1)] * 1000);
                pollCount++;
                job = apiRequestCLI([NSString stringWithFormat:@"/jobs/%@", jobId], @"GET", nil, publicKey, secretKey);
                st = [job objectForKey:@"status"];
                if ([st isKindOfClass:[NSString class]] && [terminalStates containsObject:st]) {
                    result = job;
                    break;
                }
            }
        }
        /* Merge nested "result" object up to top level while keeping top-level status */
        if (([result objectForKey:@"stdout"] == nil || [result objectForKey:@"stdout"] == [NSNull null]) &&
            [[result objectForKey:@"result"] isKindOfClass:[NSDictionary class]]) {
            NSMutableDictionary* merged = [NSMutableDictionary dictionaryWithDictionary:result];
            [merged addEntriesFromDictionary:(NSDictionary*)[result objectForKey:@"result"]];
            id topStatus = [result objectForKey:@"status"];
            if (topStatus) [merged setObject:topStatus forKey:@"status"];
            result = merged;
        }
        {
            id outVal = [result objectForKey:@"stdout"];
            id errVal = [result objectForKey:@"stderr"];
            if ([outVal isKindOfClass:[NSString class]] && [(NSString*)outVal length] > 0) {
                printf("%s", [(NSString*)outVal UTF8String]);
            }
            if ([errVal isKindOfClass:[NSString class]] && [(NSString*)errVal length] > 0) {
                fprintf(stderr, "%s", [(NSString*)errVal UTF8String]);
            }
        }
        {
            int exitCode = 0;
            id ecVal = [result objectForKey:@"exit_code"];
            if ([ecVal respondsToSelector:@selector(intValue)]) {
                exitCode = [ecVal intValue];
            }
            id finalSt = [result objectForKey:@"status"];
            if (exitCode == 0 && [finalSt isKindOfClass:[NSString class]] &&
                ([(NSString*)finalSt isEqualToString:@"failed"] ||
                 [(NSString*)finalSt isEqualToString:@"timeout"] ||
                 [(NSString*)finalSt isEqualToString:@"cancelled"])) {
                exitCode = 1;
            }
            if (exitCode != 0 && (exitCode < 1 || exitCode > 255)) exitCode = 1;
            exit(exitCode);
        }
    }

    if (dumpBootstrapId) {
        UNRequirePathId(dumpBootstrapId);
        fprintf(stderr, "Fetching bootstrap script from %s...\n", [dumpBootstrapId UTF8String]);
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/execute", dumpBootstrapId];
        NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:@"cat /tmp/bootstrap.sh", @"command", nil];
        NSDictionary* execResult = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        id jobIdObj = [execResult objectForKey:@"job_id"];
        id statusObj = [execResult objectForKey:@"status"];
        NSString* initialStatus = [statusObj isKindOfClass:[NSString class]] ? (NSString*)statusObj : nil;
        BOOL nonTerminal = [initialStatus isEqualToString:@"pending"] ||
                           [initialStatus isEqualToString:@"running"] ||
                           [initialStatus isEqualToString:@"queued"];
        id stdoutObj = [execResult objectForKey:@"stdout"];
        BOOL noStdout = (stdoutObj == nil || stdoutObj == [NSNull null]);
        if ([jobIdObj isKindOfClass:[NSString class]] && (noStdout || nonTerminal)) {
            NSString* jobId = (NSString*)jobIdObj;
            NSSet* terminalStates = [NSSet setWithArray:[NSArray arrayWithObjects:@"completed", @"failed", @"timeout", @"cancelled", nil]];
            NSDate* started = [NSDate date];
            int pollCount = 0;
            if (UNPathIdError(jobId)) {
                fprintf(stderr, "%sError: invalid job_id from API%s\n", [RED UTF8String], [RESET UTF8String]);
                exit(1);
            }
            while (1) {
                NSDictionary* job;
                id st;
                if ([[NSDate date] timeIntervalSinceDate:started] >= 600.0) {
                    fprintf(stderr, "%sError: job %s did not finish within 600s%s\n", [RED UTF8String], [jobId UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                usleep(UN_POLL_DELAYS[MIN(pollCount, UN_POLL_DELAYS_COUNT - 1)] * 1000);
                pollCount++;
                job = apiRequestCLI([NSString stringWithFormat:@"/jobs/%@", jobId], @"GET", nil, publicKey, secretKey);
                st = [job objectForKey:@"status"];
                if ([st isKindOfClass:[NSString class]] && [terminalStates containsObject:st]) {
                    execResult = job;
                    break;
                }
            }
        }
        /* Merge nested "result" object up to top level while keeping top-level status */
        if (([execResult objectForKey:@"stdout"] == nil || [execResult objectForKey:@"stdout"] == [NSNull null]) &&
            [[execResult objectForKey:@"result"] isKindOfClass:[NSDictionary class]]) {
            NSMutableDictionary* merged = [NSMutableDictionary dictionaryWithDictionary:execResult];
            [merged addEntriesFromDictionary:(NSDictionary*)[execResult objectForKey:@"result"]];
            id topStatus = [execResult objectForKey:@"status"];
            if (topStatus) [merged setObject:topStatus forKey:@"status"];
            execResult = merged;
        }
        {
            id outVal = [execResult objectForKey:@"stdout"];
            NSString* bootstrapText = [outVal isKindOfClass:[NSString class]] ? (NSString*)outVal : nil;
            int exitCode = 0;
            id ecVal = [execResult objectForKey:@"exit_code"];
            if ([ecVal respondsToSelector:@selector(intValue)]) {
                exitCode = [ecVal intValue];
            }
            id finalSt = [execResult objectForKey:@"status"];
            BOOL failed = [finalSt isKindOfClass:[NSString class]] &&
                          ([(NSString*)finalSt isEqualToString:@"failed"] ||
                           [(NSString*)finalSt isEqualToString:@"timeout"] ||
                           [(NSString*)finalSt isEqualToString:@"cancelled"]);
            if (bootstrapText && [bootstrapText length] > 0 && !failed && exitCode == 0) {
                if (dumpFile && [dumpFile length] > 0) {
                    NSData* data = [bootstrapText dataUsingEncoding:NSUTF8StringEncoding];
                    if (UNWritePrivateAtomicData(dumpFile, data, 0700)) {
                        printf("Bootstrap saved to %s\n", [dumpFile UTF8String]);
                        return;
                    } else {
                        fprintf(stderr, "%sError: Could not write to %s: write failed%s\n",
                                [RED UTF8String], [dumpFile UTF8String], [RESET UTF8String]);
                        exit(1);
                    }
                } else {
                    printf("%s", [bootstrapText UTF8String]);
                    return;
                }
            } else {
                fprintf(stderr, "%sError: Failed to fetch bootstrap (service not running or no bootstrap file)%s\n",
                        [RED UTF8String], [RESET UTF8String]);
                exit(1);
            }
        }
    }

    if (name) {
        NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:[NSDictionary dictionaryWithObjectsAndKeys:name, @"name", nil]];

        if (ports) {
            [payload setObject:UNParsePortsCLI(ports) forKey:@"ports"];
        }

        if (domains) {
            NSMutableArray* domainList = [NSMutableArray array];
            NSEnumerator* dEnum = [[domains componentsSeparatedByString:@","] objectEnumerator];
            NSString* d;
            while ((d = [dEnum nextObject]) != nil) {
                NSString* t = [d stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceCharacterSet]];
                if ([t length] > 0) [domainList addObject:t];
            }
            if ([domainList count] > 0) [payload setObject:domainList forKey:@"custom_domains"];
        }

        if (type) [payload setObject:type forKey:@"service_type"];
        if (bootstrap) [payload setObject:bootstrap forKey:@"bootstrap"];

        if (bootstrapFile) {
            NSFileManager* fm = [NSFileManager defaultManager];
            if ([fm fileExistsAtPath:bootstrapFile]) {
                NSString* content = [NSString stringWithContentsOfFile:bootstrapFile encoding:NSUTF8StringEncoding error:NULL];
                if (content) [payload setObject:content forKey:@"bootstrap_content"];
            } else {
                fprintf(stderr, "%sError: Bootstrap file not found: %s%s\n",
                        [RED UTF8String], [bootstrapFile UTF8String], [RESET UTF8String]);
                exit(1);
            }
        }

        if ([inputFiles count] > 0 || [inputFilesPath count] > 0) {
            [payload setObject:UNBuildInputFilesCLI(inputFiles, inputFilesPath) forKey:@"input_files"];
        }

        if (network) [payload setObject:network forKey:@"network_mode"];
        if (g_targetOS) [payload setObject:g_targetOS forKey:@"os"];
        if (vcpu > 0) [payload setObject:[NSNumber numberWithInt:vcpu] forKey:@"vcpu"];
        if (unfreezeOnDemand) [payload setObject:[NSNumber numberWithBool:YES] forKey:@"unfreeze_on_demand"];

        NSDictionary* result = apiRequestCLI(@"/services", @"POST", payload, publicKey, secretKey);
        // POST /services returns service_id; fall back to id
        NSString* serviceId = [result objectForKey:@"service_id"] ?: [result objectForKey:@"id"];
        printf("%sService created: %s%s\n", [GREEN UTF8String], [serviceId UTF8String], [RESET UTF8String]);
        printf("Name: %s\n", [[result objectForKey:@"name"] UTF8String]);
        if ([result objectForKey:@"url"]) {
            printf("URL: %s\n", [[result objectForKey:@"url"] UTF8String]);
        }

        NSString* envContent = buildEnvContent(envVars, envFile);
        if ([envContent length] > 0 && serviceId) {
            printf("%sSetting vault for service...%s\n", [YELLOW UTF8String], [RESET UTF8String]);
            serviceEnvSet(serviceId, envContent, publicKey, secretKey);
        }
        return;
    }

    fprintf(stderr, "%sError: Specify --name to create a service, or use --list, --info, env, etc.%s\n",
            [RED UTF8String], [RESET UTF8String]);
    exit(1);
}

/**
 * Strict basename check for server-supplied artifact filenames (matches C's
 * is_safe_artifact_filename): rejects nil/non-strings, empty, ".", "..", a
 * leading '-', path separators ('/', '\\'), NUL and other control characters
 * (< 0x20, 0x7F) and names longer than 255 bytes.
 */
static BOOL UNIsSafeArtifactFilename(id name) {
    const char* p;
    size_t len;
    if (name == nil || ![name isKindOfClass:[NSString class]]) return NO;
    p = [(NSString*)name UTF8String];
    if (p == NULL || p[0] == '\0') return NO;
    len = strlen(p);
    /* An embedded NUL would silently truncate our C string: refuse it */
    if (len != [(NSString*)name lengthOfBytesUsingEncoding:NSUTF8StringEncoding]) return NO;
    if (len > 255) return NO;
    if (strcmp(p, ".") == 0 || strcmp(p, "..") == 0) return NO;
    if (p[0] == '-') return NO;
    for (; *p; p++) {
        unsigned char c = (unsigned char)*p;
        if (c == '/' || c == '\\' || c < 0x20 || c == 0x7F) return NO;
    }
    return YES;
}

/**
 * Write content to path as a private (0600) file, atomically: refuse when
 * path is a symlink, create a temp file in the same directory under
 * umask(077) with mkstemp, fchmod 0600, write, fsync, then rename over path.
 */
static BOOL UNWritePrivateAtomic(NSString* path, NSString* content) {
    return UNWritePrivateAtomicData(path, [content dataUsingEncoding:NSUTF8StringEncoding], 0600);
}

/**
 * Binary variant of UNWritePrivateAtomic: data is written as-is and our temp
 * is fchmod'ed to mode (0600, or 0700 for executables) before the rename.
 */
static BOOL UNWritePrivateAtomicData(NSString* path, NSData* data, mode_t mode) {
    struct stat st;
    NSString* dir;
    NSString* tmpl;
    const char* tmplC;
    char tmpPath[4096];
    mode_t oldMask;
    int fd;
    const char* bytes;
    size_t left;

    if (lstat([path fileSystemRepresentation], &st) == 0 && S_ISLNK(st.st_mode)) {
        fprintf(stderr, "Error: refusing to write %s: it is a symlink\n", [path UTF8String]);
        return NO;
    }
    dir = [path stringByDeletingLastPathComponent];
    if ([dir length] == 0) dir = @".";
    tmpl = [dir stringByAppendingPathComponent:
        [NSString stringWithFormat:@".%@.XXXXXX", [path lastPathComponent]]];
    tmplC = [tmpl fileSystemRepresentation];
    if (strlen(tmplC) >= sizeof(tmpPath)) return NO;
    strcpy(tmpPath, tmplC);

    oldMask = umask(077);
    fd = mkstemp(tmpPath);
    umask(oldMask);
    if (fd < 0) return NO;
    if (fchmod(fd, mode) != 0) { close(fd); unlink(tmpPath); return NO; }

    bytes = (const char*)[data bytes];
    left = [data length];
    while (left > 0) {
        ssize_t n = write(fd, bytes, left);
        if (n <= 0) { close(fd); unlink(tmpPath); return NO; }
        bytes += n;
        left -= (size_t)n;
    }
    if (fsync(fd) != 0) { close(fd); unlink(tmpPath); return NO; }
    if (close(fd) != 0) { unlink(tmpPath); return NO; }
    if (rename(tmpPath, [path fileSystemRepresentation]) != 0) { unlink(tmpPath); return NO; }
    return YES;
}

/**
 * The accounts.csv the CLI's credentials came from, or nil (environment variables).
 * Mirrors UNGetCredentials' tiers.
 */
NSString* UNCredentialsCsvPath(void) {
    NSDictionary* env = [[NSProcessInfo processInfo] environment];
    NSInteger index = g_accountIndex;
    if (index < 0) {
        if ([[env objectForKey:@"UNSANDBOX_PUBLIC_KEY"] length] > 0 && [[env objectForKey:@"UNSANDBOX_SECRET_KEY"] length] > 0) return nil;
        if ([[env objectForKey:@"UNSANDBOX_API_KEY"] length] > 0) return nil;
        index = [env objectForKey:@"UNSANDBOX_ACCOUNT"] ? [[env objectForKey:@"UNSANDBOX_ACCOUNT"] integerValue] : 0;
    }
    NSString* home = UNHomeDirectory();
    NSString* homeCsv = home ? [home stringByAppendingPathComponent:@".unsandbox/accounts.csv"] : nil;
    {
        // homeCsv nil (no home) must not truncate the list before ./accounts.csv
        NSArray* candidates = homeCsv ? [NSArray arrayWithObjects:homeCsv, @"accounts.csv", nil]
                                      : [NSArray arrayWithObjects:@"accounts.csv", nil];
        NSEnumerator* pathEnum = [candidates objectEnumerator];
        NSString* path;
        while ((path = [pathEnum nextObject]) != nil) {
            NSString* pk = nil, *sk = nil;
            UNLoadCredentialsFromCSV(path, index, &pk, &sk);
            if ([pk length] > 0) return path;
        }
    }
    return nil;
}

/**
 * Replace the secret (2nd field) on the line whose 1st field is publicKey. Every other
 * line, field, comment and the order stay as they are. Written via UNWritePrivateAtomic.
 */
BOOL UNRewriteAccountsCsv(NSString* path, NSString* publicKey, NSString* newSecret) {
    NSString* content = UNReadStringNofollow(path);  // refuses symlinks
    if (!content) return NO;
    NSMutableArray* lines = UN_AUTORELEASE([[content componentsSeparatedByString:@"\n"] mutableCopy]);
    BOOL changed = NO;
    {
        NSUInteger i;
        for (i = 0; i < [lines count]; i++) {
            NSString* trimmed = [[lines objectAtIndex:i] stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceAndNewlineCharacterSet]];
            if ([trimmed length] == 0 || [trimmed hasPrefix:@"#"]) continue;
            NSMutableArray* fields = UN_AUTORELEASE([[[lines objectAtIndex:i] componentsSeparatedByString:@","] mutableCopy]);
            if ([fields count] >= 2 &&
                [[[fields objectAtIndex:0] stringByTrimmingCharactersInSet:[NSCharacterSet whitespaceCharacterSet]] isEqualToString:publicKey]) {
                [fields replaceObjectAtIndex:1 withObject:newSecret];
                [lines replaceObjectAtIndex:i withObject:[fields componentsJoinedByString:@","]];
                changed = YES;
                break;
            }
        }
    }
    if (!changed) return NO;

    return UNWritePrivateAtomic(path, [lines componentsJoinedByString:@"\n"]);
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
    [request setValue:[NSString stringWithFormat:@"Bearer %@", publicKey] forHTTPHeaderField:@"Authorization"];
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
        fprintf(stderr, "Error: %s\n", [([error localizedDescription] ?: @"request failed") UTF8String]);
        exit(4);
    }
    if (outRetryAfter) *outRetryAfter = UNRetryAfterHeader(response);
    id json = data ? [NSJSONSerialization JSONObjectWithData:data options:0 error:NULL] : nil;
    return [json isKindOfClass:[NSDictionary class]] ? json : [NSDictionary dictionary];
}

/**
 * un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md).
 */
void cmdKeyRotate(NSString* publicKey, NSString* secretKey, NSString* otpArg) {
    NSString* home = UNHomeDirectory();
    NSString* dir = home ? [home stringByAppendingPathComponent:@".unsandbox"] : nil;
    const char* pk = [publicKey UTF8String];
    unsigned char digest[UN_SHA256_DIGEST_LENGTH];
    UNSha256(pk, strlen(pk), digest);
    NSMutableString* hex = [NSMutableString string];
    {
        int i;
        for (i = 0; i < 8; i++) [hex appendFormat:@"%02x", digest[i]];
    }
    NSString* challengeFile = [dir stringByAppendingPathComponent:[NSString stringWithFormat:@"rotate-%@.challenge", hex]];

    NSInteger status = 0;
    NSDictionary* resp = nil;
    NSString* retryAfter = nil;
    if (!dir) {
        fprintf(stderr, "Error: HOME is not set; cannot store our rotation challenge\n");
        exit(2);
    }
    if (otpArg) {
        struct stat cst;
        if (lstat([challengeFile fileSystemRepresentation], &cst) == 0 && S_ISLNK(cst.st_mode)) {
            fprintf(stderr, "Error: refusing to read %s: it is a symlink\n", [challengeFile UTF8String]);
            exit(2);
        }
        NSString* challenge = UNReadStringNofollow(challengeFile);  // O_NOFOLLOW + regular file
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
            NSString* challenge = [[resp objectForKey:@"challenge_id"] isKindOfClass:[NSString class]] ? [resp objectForKey:@"challenge_id"] : @"";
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
                if (!UNWritePrivateAtomic(challengeFile, challenge)) {
                    fprintf(stderr, "Error: cannot save challenge to %s\n", [challengeFile UTF8String]);
                    exit(1);
                }
                printf("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE\n");
                return;
            }
        }
    }

    if (status != 200) {
        if (status == 403 && [[resp objectForKey:@"error"] isEqual:@"email_required"]) {
            fprintf(stderr, "Error: this key has no email; add one or use POST /keys/recover\n");
            exit(3);
        }
        if (status == 401) {
            fprintf(stderr, "Error: authentication failed\n");
            exit(3);
        }
        // 402 / credit-required 403 / 429: API message, top-up URL, retry hint
        if (UNPrintErrorHint(status, resp, retryAfter)) exit(4);
        id msg = [resp objectForKey:@"message"] ?: [resp objectForKey:@"error"];
        NSString* text = [msg isKindOfClass:[NSString class]] ? msg : [NSString stringWithFormat:@"HTTP %ld", (long)status];
        fprintf(stderr, "Error: %s\n", [text UTF8String]);
        exit(4);
    }
    NSString* newSecret = [[resp objectForKey:@"secret"] isKindOfClass:[NSString class]] ? [resp objectForKey:@"secret"] : nil;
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

/* Strict browser-launch URL check: http(s) scheme, non-empty host, no
 * userinfo, and no whitespace or control characters anywhere. */
static BOOL UNIsSafeBrowserUrl(NSString* url) {
    NSUInteger i, n, hostEnd;
    NSString* rest;
    NSString* authority;
    NSRange colon;
    unichar c;

    if (url == nil) return NO;
    n = [url length];
    for (i = 0; i < n; i++) {
        c = [url characterAtIndex:i];
        if (c <= 0x20 || c == 0x7f || (c >= 0x80 && c <= 0x9f)) return NO;
    }
    if ([url hasPrefix:@"https://"]) {
        rest = [url substringFromIndex:8];
    } else if ([url hasPrefix:@"http://"]) {
        rest = [url substringFromIndex:7];
    } else {
        return NO;
    }
    hostEnd = [rest rangeOfCharacterFromSet:[NSCharacterSet characterSetWithCharactersInString:@"/?#"]].location;
    authority = (hostEnd == NSNotFound) ? rest : [rest substringToIndex:hostEnd];
    if ([authority rangeOfString:@"@"].location != NSNotFound) return NO;
    colon = [authority rangeOfString:@":" options:NSBackwardsSearch];
    if (colon.location != NSNotFound) authority = [authority substringToIndex:colon.location];
    return [authority length] > 0;
}

/* Percent-encode everything outside RFC 3986 unreserved characters. */
static NSString* UNPctEncodeComponent(NSString* v) {
    NSCharacterSet* ok;
    NSString* enc;

    ok = [NSCharacterSet characterSetWithCharactersInString:
        @"abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._~"];
    enc = [v stringByAddingPercentEncodingWithAllowedCharacters:ok];
    return enc ? enc : @"";
}

/* Launch our system browser with url as a lone argv element (no shell). */
static BOOL UNOpenBrowser(NSString* url) {
    NSTask* task;
    NSArray* argv;
    BOOL ok;

    if (!UNIsSafeBrowserUrl(url)) return NO;
#ifdef __APPLE__
    argv = [NSArray arrayWithObjects:@"open", url, nil];
#else
    argv = [NSArray arrayWithObjects:@"xdg-open", url, nil];
#endif
    ok = NO;
    task = UN_AUTORELEASE([[NSTask alloc] init]);
    [task setLaunchPath:@"/usr/bin/env"];
    [task setArguments:argv];
    [task setStandardOutput:[NSFileHandle fileHandleWithNullDevice]];
    [task setStandardError:[NSFileHandle fileHandleWithNullDevice]];
    @try {
        [task launch];
        ok = YES;
    } @catch (NSException* e) {
        ok = NO;
    }
    return ok;
}

/** String or integer field of a /keys/validate response, as a string; nil otherwise. */
static NSString* UNKeyField(NSDictionary* result, NSString* k) {
    id v = [result objectForKey:k];
    if (!v || v == [NSNull null]) return nil;
    if ([v isKindOfClass:[NSString class]]) return v;
    if ([v isKindOfClass:[NSNumber class]]) return [NSString stringWithFormat:@"%lld", [v longLongValue]];
    return nil;
}

void cmdKey(NSArray* args) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);

    BOOL rotate = NO;
    BOOL buyCredit = NO;
    NSString* otp = nil;
    {
        NSUInteger i;
        for (i = 0; i < [args count]; i++) {
            if ([[args objectAtIndex:i] isEqualToString:@"--buy-credit"]) {
                buyCredit = YES;
            } else if ([[args objectAtIndex:i] isEqualToString:@"--rotate"]) {
                rotate = YES;
            } else if ([[args objectAtIndex:i] isEqualToString:@"--otp"] && i + 1 < [args count]) {
                otp = [args objectAtIndex:++i];
            }
        }
    }
    if (rotate) {
        cmdKeyRotate(publicKey, secretKey, otp);
        return;
    }
    if (buyCredit) {
        // Open our portal's buy credit page (CLI_SPEC.md "un key --buy-credit").
        NSString* url = [NSString stringWithFormat:@"%@/buy-credit?key=%@", UN_PORTAL_BASE, UNPctEncodeComponent(publicKey)];
        if (!UNIsSafeBrowserUrl(url)) {
            fprintf(stderr, "%sError: refusing to open unsafe portal URL (must be http(s)://host with no whitespace/control characters)%s\n",
                    [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        printf("Opening buy credit page in browser...\n");
        printf("If browser doesn't open, visit: %s\n", [url UTF8String]);
        UNOpenBrowser(url);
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
    [request setValue:[NSString stringWithFormat:@"Bearer %@", publicKey] forHTTPHeaderField:@"Authorization"];
    if ([secretKey length] > 0) {
        [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
        [request setValue:UNComputeSignature(secretKey, timestamp, @"POST", path, @"") forHTTPHeaderField:@"X-Signature"];
    }
    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* data = UNSendSynchronousRequest(request, &response, &error);
    NSInteger code = response ? [response statusCode] : 0;
    if (code == 0) {
        fprintf(stderr, "%sError: %s%s\n", [RED UTF8String], [([error localizedDescription] ?: @"request failed") UTF8String], [RESET UTF8String]);
        exit(1);
    }
    id parsed = data ? [NSJSONSerialization JSONObjectWithData:data options:0 error:NULL] : nil;
    NSDictionary* result = [parsed isKindOfClass:[NSDictionary class]] ? parsed : [NSDictionary dictionary];

    NSString* state = nil;
    NSString* reason = nil;
    if (code == 200) {
        state = UNKeyField(result, @"status");
        if (!state) state = [[result objectForKey:@"valid"] boolValue] ? @"active" : @"invalid";
        reason = [NSString stringWithFormat:@"status %@", state];
    } else if (code == 401) {
        reason = UNKeyField(result, @"error") ?: @"unauthorized";
        if ([reason isEqualToString:@":expired"] || [reason isEqualToString:@"expired"]) state = @"expired";
        else if ([reason isEqualToString:@":suspended"] || [reason isEqualToString:@"suspended"]) state = @"suspended";
        else state = @"invalid";
    } else {
        if (!UNPrintErrorHint(code, result, UNRetryAfterHeader(response))) {
            NSString* msg = UNKeyField(result, @"message") ?: UNKeyField(result, @"error") ?: @"";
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
    NSString* vt = UNKeyField(result, @"valid_through");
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
    NSString* billing = UNKeyField(result, @"billing");
    if ([billing length] == 0) {
        NSString* tier = [[result objectForKey:@"tier"] isKindOfClass:[NSNumber class]] ? UNKeyField(result, @"tier") : nil;
        if (!tier) billing = @"N/A";
        else if ([tier isEqualToString:@"-1"]) billing = @"free";
        else if ([tier isEqualToString:@"0"]) billing = @"demo";
        else billing = @"credit";
    }
    printf("Billing: %s\n", [billing UTF8String]);
    printf("Concurrency: %s\n", [(UNKeyField(result, @"concurrency") ?: @"N/A") UTF8String]);
    NSString* creditUsd = [billing isEqualToString:@"credit"] && [[result objectForKey:@"credit_balance_usd"] isKindOfClass:[NSString class]]
        ? [result objectForKey:@"credit_balance_usd"] : nil;
    if (creditUsd) printf("Credit: $%s\n", [creditUsd UTF8String]);
    printf("Status: %s\n", [(UNKeyField(result, @"status") ?: @"N/A") UTF8String]);
    printf("Expires: %s\n", [expires UTF8String]);
    printf("Time Remaining: %s\n", [remaining UTF8String]);
}

void cmdImage(NSArray* args) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);

    BOOL listMode = NO;
    NSString* listFilter = nil;
    NSString* description = nil;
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

    {
        NSUInteger i;
        for (i = 0; i < [args count]; i++) {
            NSString* arg = [args objectAtIndex:i];
            if ([arg isEqualToString:@"--list"] || [arg isEqualToString:@"-l"]) {
                listMode = YES;
            } else if ([arg isEqualToString:@"--owned"]) {
                listMode = YES;
                listFilter = @"owned";
            } else if ([arg isEqualToString:@"--shared"]) {
                listMode = YES;
                listFilter = @"shared";
            } else if ([arg isEqualToString:@"--public"]) {
                listMode = YES;
                listFilter = @"public";
            } else if ([arg isEqualToString:@"--description"] && i + 1 < [args count]) {
                description = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--info"] && i + 1 < [args count]) {
                infoId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--delete"] && i + 1 < [args count]) {
                deleteId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--lock"] && i + 1 < [args count]) {
                lockId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--unlock"] && i + 1 < [args count]) {
                unlockId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--publish"] && i + 1 < [args count]) {
                publishId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--source-type"] && i + 1 < [args count]) {
                sourceType = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--visibility"] && i + 2 < [args count]) {
                visibilityId = [args objectAtIndex:++i];
                visibilityMode = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--spawn"] && i + 1 < [args count]) {
                spawnId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--clone"] && i + 1 < [args count]) {
                cloneId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--name"] && i + 1 < [args count]) {
                name = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--ports"] && i + 1 < [args count]) {
                ports = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--grant"] && i + 1 < [args count]) {
                grantId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--revoke"] && i + 1 < [args count]) {
                revokeId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--trusted"] && i + 1 < [args count]) {
                trustedId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--trusted-key"] && i + 1 < [args count]) {
                trustedKey = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--transfer"] && i + 1 < [args count]) {
                transferId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--to-key"] && i + 1 < [args count]) {
                toKey = [args objectAtIndex:++i];
            }
        }
    }

    if (listMode) {
        // --owned / --shared / --public map to GET /images/{owned,shared,public}
        NSString* listEndpoint = listFilter ? [NSString stringWithFormat:@"/images/%@", listFilter] : @"/images";
        NSDictionary* result = apiRequestCLI(listEndpoint, @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (infoId) {
        UNRequirePathId(infoId);
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@", infoId];
        NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (deleteId) {
        UNRequirePathId(deleteId);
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
        UNRequirePathId(lockId);
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/lock", lockId];
        apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
        printf("%sImage locked: %s%s\n", [GREEN UTF8String], [lockId UTF8String], [RESET UTF8String]);
        return;
    }

    if (unlockId) {
        UNRequirePathId(unlockId);
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/unlock", unlockId];
        NSInteger statusCode = 0;
        NSDictionary* response = apiRequestWithStatusCLI(endpoint, @"POST", [NSDictionary dictionary], publicKey, secretKey, &statusCode);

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
        NSMutableDictionary* payload = [NSMutableDictionary dictionaryWithDictionary:[NSDictionary dictionaryWithObjectsAndKeys:
            sourceType, @"source_type",
            publishId, @"source_id",
            nil]];
        if (name) [payload setObject:name forKey:@"name"];
        if ([description length] > 0) [payload setObject:description forKey:@"description"];

        NSDictionary* result = apiRequestCLI(@"/images", @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%sImage published%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (visibilityId && visibilityMode) {
        UNRequirePathId(visibilityId);
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/visibility", visibilityId];
        NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:visibilityMode, @"visibility", nil];
        apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        printf("%sImage visibility set to %s: %s%s\n", [GREEN UTF8String], [visibilityMode UTF8String], [visibilityId UTF8String], [RESET UTF8String]);
        return;
    }

    if (spawnId) {
        UNRequirePathId(spawnId);
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/spawn", spawnId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (name) [payload setObject:name forKey:@"name"];
        if (ports) {
            [payload setObject:UNParsePortsCLI(ports) forKey:@"ports"];
        }

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%sService spawned from image%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (cloneId) {
        UNRequirePathId(cloneId);
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/clone", cloneId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (name) [payload setObject:name forKey:@"name"];
        if ([description length] > 0) [payload setObject:description forKey:@"description"];

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%sImage cloned%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (grantId) {
        if (!trustedKey) {
            fprintf(stderr, "%sError: --grant requires --trusted-key%s\n", [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        UNRequirePathId(grantId);
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/grant", grantId];
        NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:trustedKey, @"api_key", nil];
        apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        printf("%sAccess granted to %s%s\n", [GREEN UTF8String], [trustedKey UTF8String], [RESET UTF8String]);
        return;
    }

    if (revokeId) {
        if (!trustedKey) {
            fprintf(stderr, "%sError: --revoke requires --trusted-key%s\n", [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        UNRequirePathId(revokeId);
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/revoke", revokeId];
        NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:trustedKey, @"api_key", nil];
        apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        printf("%sAccess revoked from %s%s\n", [GREEN UTF8String], [trustedKey UTF8String], [RESET UTF8String]);
        return;
    }

    if (trustedId) {
        UNRequirePathId(trustedId);
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/trusted", trustedId];
        NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (transferId) {
        if (!toKey) {
            fprintf(stderr, "%sError: --transfer requires --to-key%s\n", [RED UTF8String], [RESET UTF8String]);
            exit(1);
        }
        UNRequirePathId(transferId);
        NSString* endpoint = [NSString stringWithFormat:@"/images/%@/transfer", transferId];
        NSDictionary* payload = [NSDictionary dictionaryWithObjectsAndKeys:toKey, @"to_api_key", nil];
        NSInteger statusCode = 0;
        NSDictionary* response = apiRequestWithStatusCLI(endpoint, @"POST", payload, publicKey, secretKey, &statusCode);

        if (statusCode == 428) {
            NSData* bodyData = [NSJSONSerialization dataWithJSONObject:payload options:0 error:NULL];
            NSString* bodyStr = UN_AUTORELEASE([[NSString alloc] initWithData:bodyData encoding:NSUTF8StringEncoding]);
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

    fprintf(stderr, "%sError: Use --list, --owned, --shared, --public, --info, --delete, --lock, --unlock, --publish, --visibility, --spawn, --clone, --grant, --revoke, --trusted, or --transfer%s\n",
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
    NSString* shell = nil;
    BOOL hot = NO;

    {
        NSUInteger i;
        for (i = 0; i < [args count]; i++) {
            NSString* arg = [args objectAtIndex:i];
            if ([arg isEqualToString:@"--list"] || [arg isEqualToString:@"-l"]) {
                listMode = YES;
            } else if ([arg isEqualToString:@"--info"] && i + 1 < [args count]) {
                infoId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--session"] && i + 1 < [args count]) {
                sessionId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--service"] && i + 1 < [args count]) {
                serviceId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--restore"] && i + 1 < [args count]) {
                restoreId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--delete"] && i + 1 < [args count]) {
                deleteId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--lock"] && i + 1 < [args count]) {
                lockId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--unlock"] && i + 1 < [args count]) {
                unlockId = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--clone"] && i + 1 < [args count]) {
                cloneId = [args objectAtIndex:++i];
            } else if (([arg isEqualToString:@"--type"] || [arg isEqualToString:@"--clone-type"]) && i + 1 < [args count]) {
                cloneType = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--name"] && i + 1 < [args count]) {
                name = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--ports"] && i + 1 < [args count]) {
                ports = [args objectAtIndex:++i];
            } else if (([arg isEqualToString:@"--shell"] || [arg isEqualToString:@"-s"]) && i + 1 < [args count]) {
                shell = [args objectAtIndex:++i];
            } else if ([arg isEqualToString:@"--hot"]) {
                hot = YES;
            }
        }
    }

    if (listMode) {
        NSDictionary* result = apiRequestCLI(@"/snapshots", @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (infoId) {
        UNRequirePathId(infoId);
        NSString* endpoint = [NSString stringWithFormat:@"/snapshots/%@", infoId];
        NSDictionary* result = apiRequestCLI(endpoint, @"GET", nil, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (sessionId) {
        UNRequirePathId(sessionId);
        NSString* endpoint = [NSString stringWithFormat:@"/sessions/%@/snapshot", sessionId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (name) [payload setObject:name forKey:@"name"];
        if (hot) [payload setObject:[NSNumber numberWithBool:YES] forKey:@"hot"];

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%sSnapshot created%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (serviceId) {
        UNRequirePathId(serviceId);
        NSString* endpoint = [NSString stringWithFormat:@"/services/%@/snapshot", serviceId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        if (name) [payload setObject:name forKey:@"name"];
        if (hot) [payload setObject:[NSNumber numberWithBool:YES] forKey:@"hot"];

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%sSnapshot created%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (restoreId) {
        UNRequirePathId(restoreId);
        NSString* endpoint = [NSString stringWithFormat:@"/snapshots/%@/restore", restoreId];
        NSDictionary* result = apiRequestCLI(endpoint, @"POST", [NSDictionary dictionary], publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%sSnapshot restored%s\n", [GREEN UTF8String], [RESET UTF8String]);
        printf("%s\n", [jsonString UTF8String]);
        return;
    }

    if (deleteId) {
        UNRequirePathId(deleteId);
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
        UNRequirePathId(lockId);
        NSString* endpoint = [NSString stringWithFormat:@"/snapshots/%@/lock", lockId];
        apiRequestCLI(endpoint, @"POST", nil, publicKey, secretKey);
        printf("%sSnapshot locked: %s%s\n", [GREEN UTF8String], [lockId UTF8String], [RESET UTF8String]);
        return;
    }

    if (unlockId) {
        UNRequirePathId(unlockId);
        NSString* endpoint = [NSString stringWithFormat:@"/snapshots/%@/unlock", unlockId];
        NSInteger statusCode = 0;
        NSDictionary* response = apiRequestWithStatusCLI(endpoint, @"POST", [NSDictionary dictionary], publicKey, secretKey, &statusCode);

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
        UNRequirePathId(cloneId);
        NSString* endpoint = [NSString stringWithFormat:@"/snapshots/%@/clone", cloneId];
        NSMutableDictionary* payload = [NSMutableDictionary dictionary];
        [payload setObject:(cloneType ?: @"session") forKey:@"type"];
        if (name) [payload setObject:name forKey:@"name"];
        if (ports) {
            [payload setObject:UNParsePortsCLI(ports) forKey:@"ports"];
        }
        if (shell) [payload setObject:shell forKey:@"shell"];

        NSDictionary* result = apiRequestCLI(endpoint, @"POST", payload, publicKey, secretKey);
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:result options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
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
    if ([since length] > 0) [parts addObject:[NSString stringWithFormat:@"since=%@", UNPaasEncode(since)]];
    if ([grep length] > 0) [parts addObject:[NSString stringWithFormat:@"grep=%@", UNPaasEncode(grep)]];
    if ([level length] > 0) [parts addObject:[NSString stringWithFormat:@"level=%@", UNPaasEncode(level)]];
    return [parts count] ? [NSString stringWithFormat:@"?%@", [parts componentsJoinedByString:@"&"]] : @"";
}

static NSMutableURLRequest* UNPaasRequest(NSString* path, NSString* query, NSString* publicKey, NSString* secretKey) {
    NSURL* url = [NSURL URLWithString:[NSString stringWithFormat:@"%@%@%@", UN_PORTAL_BASE, path, query]];
    NSMutableURLRequest* request = [NSMutableURLRequest requestWithURL:url];
    [request setHTTPMethod:@"GET"];
    long timestamp = (long)[[NSDate date] timeIntervalSince1970];
    [request setValue:[NSString stringWithFormat:@"Bearer %@", publicKey] forHTTPHeaderField:@"Authorization"];
    [request setValue:[NSString stringWithFormat:@"%ld", timestamp] forHTTPHeaderField:@"X-Timestamp"];
    [request setValue:UNComputeSignature(secretKey ?: @"", timestamp, @"GET", path, @"") forHTTPHeaderField:@"X-Signature"];
    return request;
}

static NSString* UNPaasCursorPath(void) {
    NSString* home = [[[NSProcessInfo processInfo] environment] objectForKey:@"HOME"];
    return [home length] ? [home stringByAppendingPathComponent:@".unsandbox/paas_log_cursor"] : nil;
}

/* A non-empty --cursor-file wins and never consults HOME; nil/empty falls
 * back to the default ~/.unsandbox/paas_log_cursor. */
static NSString* UNPaasCursorResolve(NSString* cursorFile) {
    return [cursorFile length] ? cursorFile : UNPaasCursorPath();
}

static NSString* UNPaasCursorRead(NSString* cursorFile) {
    NSString* p = UNPaasCursorResolve(cursorFile);
    NSString* txt = p ? UNReadStringNofollow(p) : nil;  // refuses a symlinked cursor
    long ts = txt ? atol([txt UTF8String]) : 0;
    if (ts <= 0) return nil;
    long ago = (long)[[NSDate date] timeIntervalSince1970] - ts;
    return [NSString stringWithFormat:@"%lds", ago < 5 ? 5L : ago];
}

static void UNPaasCursorWrite(NSString* cursorFile) {
    NSString* p = UNPaasCursorResolve(cursorFile);
    NSString* now;
    if (!p) return;
    if (![cursorFile length]) {
        /* Default path only: create/chmod ~/.unsandbox as 0700. A custom
         * --cursor-file never creates or chmods its parent directory. */
        const char* dir = [[p stringByDeletingLastPathComponent] fileSystemRepresentation];
        mkdir(dir, 0700);
        chmod(dir, 0700);
    }
    now = [NSString stringWithFormat:@"%ld\n", (long)[[NSDate date] timeIntervalSince1970]];
    UNWritePrivateAtomic(p, now);
}

static void UNPaasTagged(NSString* src, NSString* line) {
    printf("\033[36m%-12s\033[0m %s\n", [src UTF8String], [line UTF8String]);
    fflush(stdout);
}

/** SSE stream reader: prints each "data:" event as it arrives. */
@interface UNPaasSSEDelegate : UNURLLoader {
    NSDate* _lastRecv;
    NSMutableData* _sseBuf;
}
- (NSDate*)lastRecv;
- (void)setLastRecv:(NSDate*)date;
@end

@implementation UNPaasSSEDelegate

#if !__has_feature(objc_arc)
- (void)dealloc {
    [_lastRecv release];
    [_sseBuf release];
    [super dealloc];
}
#endif

- (BOOL)usesDeadline { return NO; }
- (NSDate*)lastRecv { return _lastRecv; }
- (void)setLastRecv:(NSDate*)date {
    if (_lastRecv != date) {
        UN_RELEASE(_lastRecv);
        _lastRecv = UN_RETAIN(date);
    }
}

- (void)connection:(NSURLConnection*)connection didReceiveData:(NSData*)data {
    if ([_response statusCode] != 200) {
        // Keep the (bounded) error body so we can show our API's message
        if ([_body length] < 65536) [_body appendData:data];
        return;
    }
    if (!_sseBuf) _sseBuf = [[NSMutableData alloc] init];
    [_sseBuf appendData:data];
    while (1) {
        // Find the "\n\n" event separator
        const char* bytes = (const char*)[_sseBuf bytes];
        NSUInteger len = [_sseBuf length];
        NSUInteger cut = NSNotFound;
        NSUInteger k;
        for (k = 0; k + 1 < len; k++) {
            if (bytes[k] == '\n' && bytes[k + 1] == '\n') { cut = k; break; }
        }
        if (cut == NSNotFound) break;
        NSString* ev = UN_AUTORELEASE([[NSString alloc] initWithData:[_sseBuf subdataWithRange:NSMakeRange(0, cut)]
                                                            encoding:NSUTF8StringEncoding]);
        [_sseBuf replaceBytesInRange:NSMakeRange(0, cut + 2) withBytes:NULL length:0];
        NSEnumerator* lineEnum = [[ev componentsSeparatedByString:@"\n"] objectEnumerator];
        NSString* line;
        while ((line = [lineEnum nextObject]) != nil) {
            if (![line hasPrefix:@"data: "]) continue;
            NSString* payload = [line substringFromIndex:6];
            if ([payload isEqualToString:@":keepalive"]) continue;
            [self setLastRecv:[NSDate date]];
            id obj = [NSJSONSerialization JSONObjectWithData:[payload dataUsingEncoding:NSUTF8StringEncoding] options:0 error:NULL];
            if ([obj isKindOfClass:[NSDictionary class]]) {
                NSString* l = [obj objectForKey:@"line"];
                NSString* src = [obj objectForKey:@"source"];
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

@end

static int UNPaasStream(NSString* source, NSString* grep, NSString* level, NSString* publicKey, NSString* secretKey) {
    NSString* path = [NSString stringWithFormat:@"/logs/%@/stream", source];
    fprintf(stderr, "Streaming %s logs... (Ctrl+C to stop)\n", [source UTF8String]);
    unsigned delay = 2;
    BOOL reconnect = NO;
    NSDate* lastRecv = nil;  // retained across iterations (MRC)
    int rc = -1;
    while (rc < 0) {
        UN_POOL_TYPE pool = UN_POOL_NEW();
        NSString* since = nil;
        if (reconnect && lastRecv) {
            long gap = (long)(-[lastRecv timeIntervalSinceNow]) + 5;
            since = [NSString stringWithFormat:@"%lds", gap < 10 ? 10L : gap];
        }
        // Fresh HMAC headers each connection (timestamps expire)
        NSMutableURLRequest* request = UNPaasRequest(path, UNPaasQuery(0, since, grep, level), publicKey, secretKey);
        [request setValue:@"text/event-stream" forHTTPHeaderField:@"Accept"];
        [request setTimeoutInterval:120];
        UNPaasSSEDelegate* d = UN_AUTORELEASE([[UNPaasSSEDelegate alloc] init]);
        [d setLastRecv:lastRecv];
        NSDate* started = [NSDate date];
        [d runRequest:request];
        NSDate* newLast = UN_RETAIN([d lastRecv]);
        UN_RELEASE(lastRecv);
        lastRecv = newLast;
        if (-[started timeIntervalSinceNow] > 30) delay = 2;
        NSInteger st = [[d response] statusCode];
        if (st != 200 && UNPrintErrorHint(st, UNParseErrorBody([d body]), UNRetryAfterHeader([d response]))) {
            // 402 / credit-required 403 / 429: API message, top-up URL, retry hint
            rc = 1;
        } else if (st == 401 || st == 403) {
            fprintf(stderr, "Error: HTTP %ld (auth failed)\n", (long)st);
            rc = 1;
        } else if (st == 200 || st == 0 || st >= 500) {
            sleep(delay);
            delay = delay * 2 > 30 ? 30 : delay * 2;
            reconnect = YES;
        } else {
            fprintf(stderr, "Error: HTTP %ld\n", (long)st);
            rc = 1;
        }
        UN_POOL_DRAIN(pool);
    }
    UN_RELEASE(lastRecv);
    return rc;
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
        "  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)\n"
        "  -p KEY             Public key\n"
        "  -k KEY             Secret key\n"
        "  -h                 Show this help\n\n"
        "Requires a partner API key with log access enabled.\n");
}

/** `un paas logs [options]` (also reached as the older `un logs`). Returns the exit code. */
int cmdPaasLogs(NSArray* args) {
    NSString* source = @"all";
    NSInteger lines = 100;
    NSString *since = nil, *grepPattern = nil, *level = nil, *cliPk = nil, *cliSk = nil, *cursorFile = nil;
    BOOL follow = NO, json = NO;
    NSUInteger n = [args count];
    {
        NSUInteger i;
        for (i = 0; i < n; i++) {
            NSString* a = [args objectAtIndex:i];
            BOOL hasNext = i + 1 < n;
            if ([a isEqualToString:@"-p"] && hasNext) cliPk = [args objectAtIndex:++i];
            else if ([a isEqualToString:@"-k"] && hasNext) cliSk = [args objectAtIndex:++i];
            else if ([a isEqualToString:@"--account"]) {
                if (!hasNext) {
                    fprintf(stderr, "%sError: --account requires a non-negative integer%s\n",
                            [RED UTF8String], [RESET UTF8String]);
                    exit(1);
                }
                g_accountIndex = UNParseAccountIndex([args objectAtIndex:++i]);
            }
            else if ([a hasPrefix:@"--account="]) {
                g_accountIndex = UNParseAccountIndex([a substringFromIndex:10]);
            }
            else if ([a isEqualToString:@"--source"] && hasNext) source = [args objectAtIndex:++i];
            else if ([a isEqualToString:@"--all"]) source = @"all";
            else if ([a isEqualToString:@"--api"]) source = @"api";
            else if ([a isEqualToString:@"--portal"]) source = @"portal";
            else if ([a isEqualToString:@"--pool"] && hasNext) source = [NSString stringWithFormat:@"pool/%@", [args objectAtIndex:++i]];
            else if (([a isEqualToString:@"--lines"] || [a isEqualToString:@"-n"]) && hasNext) {
                lines = [[args objectAtIndex:++i] integerValue];
                if (lines < 1) lines = 1;
                if (lines > 10000) lines = 10000;
            }
            else if ([a isEqualToString:@"--since"] && hasNext) since = [args objectAtIndex:++i];
            else if ([a isEqualToString:@"--grep"] && hasNext) grepPattern = [args objectAtIndex:++i];
            else if (([a isEqualToString:@"--level"] || [a isEqualToString:@"-l"]) && hasNext) level = [args objectAtIndex:++i];
            else if ([a isEqualToString:@"--follow"] || [a isEqualToString:@"-f"]) follow = YES;
            else if ([a isEqualToString:@"--json"]) json = YES;
            else if ([a isEqualToString:@"--cursor-file"] && hasNext) cursorFile = [args objectAtIndex:++i];
            else if ([a hasPrefix:@"--cursor-file="]) cursorFile = [a substringFromIndex:[@"--cursor-file=" length]];
            else if ([a isEqualToString:@"-h"] || [a isEqualToString:@"--help"]) { UNPaasHelp(); return 0; }
        }
    }

    NSString *publicKey = nil, *secretKey = nil;
    if ([cliPk length] && [cliSk length]) { publicKey = cliPk; secretKey = cliSk; }
    else UNGetApiKeysCLI(&publicKey, &secretKey);

    if (follow) return UNPaasStream(source, grepPattern, level, publicKey, secretKey);

    if (!since) since = UNPaasCursorRead(cursorFile) ?: @"5m";
    NSString* path = [NSString stringWithFormat:@"/logs/%@", source];
    NSMutableURLRequest* request = UNPaasRequest(path, UNPaasQuery(lines, since, grepPattern, level), publicKey, secretKey);
    [request setTimeoutInterval:60];
    NSHTTPURLResponse* response = nil;
    NSError* error = nil;
    NSData* data = UNSendSynchronousRequest(request, &response, &error);
    NSInteger status = [response statusCode];
    if (!response) {
        fprintf(stderr, "Error: Network error fetching logs: %s\n", [[error localizedDescription] UTF8String]);
        return 1;
    }
    id obj = data ? [NSJSONSerialization JSONObjectWithData:data options:0 error:NULL] : nil;
    if (status != 200) {
        NSDictionary* errJson = [obj isKindOfClass:[NSDictionary class]] ? obj : nil;
        // 402 / credit-required 403 / 429: API message, top-up URL, retry hint
        if (UNPrintErrorHint(status, errJson, UNRetryAfterHeader(response))) return 1;
        NSString* err = [errJson objectForKey:@"error"];
        if ([err isKindOfClass:[NSString class]]) fprintf(stderr, "Error: HTTP %ld — %s\n", (long)status, [err UTF8String]);
        else fprintf(stderr, "Error: HTTP %ld\n", (long)status);
        return 1;
    }
    UNPaasCursorWrite(cursorFile);
    if (json) {
        printf("%s\n", [UN_AUTORELEASE([[NSString alloc] initWithData:data encoding:NSUTF8StringEncoding]) UTF8String]);
        return 0;
    }
    NSArray* entries = [obj isKindOfClass:[NSDictionary class]] ? [obj objectForKey:@"lines"] : nil;
    if (![entries isKindOfClass:[NSArray class]]) {
        fprintf(stderr, "Error: Invalid response format\n");
        return 1;
    }
    {
        NSEnumerator* eEnum = [entries objectEnumerator];
        id e;
        while ((e = [eEnum nextObject]) != nil) {
            if ([e isKindOfClass:[NSString class]]) printf("%s\n", [e UTF8String]);
            else if ([e isKindOfClass:[NSDictionary class]] && [[e objectForKey:@"line"] isKindOfClass:[NSString class]]) {
                if ([[e objectForKey:@"source"] isKindOfClass:[NSString class]]) UNPaasTagged([e objectForKey:@"source"], [e objectForKey:@"line"]);
                else printf("%s\n", [[e objectForKey:@"line"] UTF8String]);
            }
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
    [request setHTTPMethod:@"GET"];
    [request setTimeoutInterval:10];

    NSHTTPURLResponse* response = nil;
    NSData* data = UNSendSynchronousRequest(request, &response, NULL);
    NSInteger statusCode = [response statusCode];
    id responseData = data ? [NSJSONSerialization JSONObjectWithData:data options:0 error:NULL] : nil;

    if (statusCode == 200) {
        printf("%sAPI is healthy%s\n", [GREEN UTF8String], [RESET UTF8String]);
    } else {
        printf("%sAPI may be unhealthy%s\n", [RED UTF8String], [RESET UTF8String]);
    }

    if (responseData) {
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:responseData options:NSJSONWritingPrettyPrinted error:NULL];
        NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
        printf("%s\n", [jsonString UTF8String]);
    }
}

// ============================================================================
// Version Command
// ============================================================================

void cmdVersion(void) {
    printf("un.m version 4.4.0\n");
    printf("API: %s\n", [UN_API_BASE UTF8String]);
    printf("Portal: %s\n", [UN_PORTAL_BASE UTF8String]);
}

void cmdLanguages(BOOL jsonOutput) {
    NSString* publicKey, *secretKey;
    UNGetApiKeysCLI(&publicKey, &secretKey);

    NSDictionary* result = apiRequestCLI(@"/languages", @"GET", nil, publicKey, secretKey);
    NSArray* languages = [result objectForKey:@"languages"];

    if (jsonOutput) {
        // Output as JSON array
        NSError* error = nil;
        NSData* jsonData = [NSJSONSerialization dataWithJSONObject:languages options:0 error:&error];
        if (!error && jsonData) {
            NSString* jsonString = UN_AUTORELEASE([[NSString alloc] initWithData:jsonData encoding:NSUTF8StringEncoding]);
            printf("%s\n", [jsonString UTF8String]);
        }
    } else {
        // Output one language per line
        {
            NSEnumerator* langEnum = [languages objectEnumerator];
            NSString* lang;
            while ((lang = [langEnum nextObject]) != nil) {
                printf("%s\n", [lang UTF8String]);
            }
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
    printf("  --shell NAME    Shell/REPL (default: bash)\n");
    printf("  --tmux          Enable tmux persistence\n");
    printf("  --screen        Enable screen persistence\n\n");
    printf("Service options:\n");
    printf("  --list          List services\n");
    printf("  --info ID       Get service details\n");
    printf("  --logs ID       Get all service logs\n");
    printf("  --tail ID       Get last 9000 lines of service logs\n");
    printf("  --freeze ID     Freeze service\n");
    printf("  --unfreeze ID   Unfreeze service\n");
    printf("  --destroy ID    Destroy service\n");
    printf("  --lock ID       Lock service to prevent deletion\n");
    printf("  --unlock ID     Unlock service\n");
    printf("  --add-domain ID     Add custom domains (requires --domains)\n");
    printf("  --remove-domain ID  Remove custom domains (requires --domains)\n");
    printf("  --set-domains ID    Replace all custom domains (requires --domains)\n");
    printf("  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request\n");
    printf("  --no-auto-unfreeze ID     Disable auto-unfreeze\n");
    printf("  --show-freeze-page ID     Show freeze page when frozen (default)\n");
    printf("  --no-show-freeze-page ID  Return JSON error when frozen\n");
    printf("  --fork ID                 Fork a running service into a new service\n");
    printf("  --no-start                Create the fork without starting it (with --fork)\n");
    printf("  --cron ID                 Get service cron configuration and recent runs\n");
    printf("  --cron-set ID SCHEDULE COMMAND  Set service cron entry\n");
    printf("  --cron-sync ID            Sync cron entries from /etc/crontabs/root\n");
    printf("  --cron-clear ID           Clear all cron entries for service\n");
    printf("  --max-unattended N        Max unattended cron runs 1-100 (with --cron-set/--cron-sync)\n");
    printf("  --json                    Output raw JSON (with --fork/--cron*)\n");
    printf("  --domains DOMAINS   Comma-separated custom domains\n");
    printf("  --name NAME     Create service with name\n");
    printf("  --ports PORTS   Comma-separated ports\n");
    printf("  --bootstrap CMD Bootstrap command\n");
    printf("  --dump-bootstrap ID [FILE]  Dump bootstrap script\n");
    printf("  --dump-file FILE            File to save bootstrap (with --dump-bootstrap)\n\n");
    printf("Image options:\n");
    printf("  --list, -l          List all images\n");
    printf("  --owned             List only images you own\n");
    printf("  --shared            List images shared with you\n");
    printf("  --public            List public images\n");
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
    printf("  --description TEXT  Description for published or cloned image\n");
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

static int UNMain(int argc, const char* argv[]) {
    {
        if (argc < 2) {
            showHelp();
            return 1;
        }

        NSMutableArray* args = [NSMutableArray array];
        {
            int i;
            for (i = 1; i < argc; i++) {
                [args addObject:[NSString stringWithUTF8String:argv[i]]];
            }
        }

        // Global --os OS / --os=OS: remove it from args and validate it
        // before any credential lookup or request
        {
            NSUInteger i;
            for (i = 0; i < [args count]; ) {
                NSString* a = [args objectAtIndex:i];
                NSString* value = nil;
                NSUInteger consumed = 0;
                if ([a isEqualToString:@"--os"]) {
                    value = i + 1 < [args count] ? [args objectAtIndex:i + 1] : @"";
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
        }
        if ([args count] == 0) {
            showHelp();
            return 1;
        }

        // Strip and strictly validate global --account N / --account=N before subcommand dispatch
        {
            NSMutableArray* filteredArgs = [NSMutableArray array];
            NSUInteger i;
            for (i = 0; i < [args count]; i++) {
                NSString* a = [args objectAtIndex:i];
                if ([a isEqualToString:@"--account"]) {
                    if (i + 1 >= [args count]) {
                        fprintf(stderr, "%sError: --account requires a non-negative integer%s\n",
                                [RED UTF8String], [RESET UTF8String]);
                        exit(1);
                    }
                    g_accountIndex = UNParseAccountIndex([args objectAtIndex:++i]);
                } else if ([a hasPrefix:@"--account="]) {
                    g_accountIndex = UNParseAccountIndex([a substringFromIndex:10]);
                } else {
                    [filteredArgs addObject:a];
                }
            }
            args = filteredArgs;
        }
        if ([args count] == 0) {
            showHelp();
            return 1;
        }

        NSString* firstArg = [args objectAtIndex:0];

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
            {
                NSUInteger i;
                for (i = 1; i < [args count]; i++) {
                    if ([[args objectAtIndex:i] isEqualToString:@"--json"]) {
                        jsonOutput = YES;
                    }
                }
            }
            cmdLanguages(jsonOutput);
        } else if ([firstArg isEqualToString:@"key"]) {
            cmdKey([args subarrayWithRange:NSMakeRange(1, [args count] - 1)]);
        } else if ([firstArg isEqualToString:@"snapshot"]) {
            cmdSnapshot([args subarrayWithRange:NSMakeRange(1, [args count] - 1)]);
        } else if ([firstArg isEqualToString:@"paas"]) {
            if ([args count] < 2 || ![[args objectAtIndex:1] isEqualToString:@"logs"]) {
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

int main(int argc, const char* argv[]) {
    UN_POOL_TYPE pool = UN_POOL_NEW();
    int rc = UNMain(argc, argv);
    UN_POOL_DRAIN(pool);
    return rc;
}

#endif
