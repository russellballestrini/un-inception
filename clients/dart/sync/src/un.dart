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


// un.dart - Unsandbox CLI Client (Dart Implementation)
// Run: dart un.dart [options] <source_file>
// Compile: dart compile exe un.dart -o un
// Requires: UNSANDBOX_API_KEY environment variable

import 'dart:io';
import 'dart:convert';
import 'dart:math' show Random;

// SHA-256 and HMAC-SHA256 in plain Dart: no package:crypto, so un.dart runs
// with no pubspec, and the secret never leaves this process.
const List<int> _k256 = [
  0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
  0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
  0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
  0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
  0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
  0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
  0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
  0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
];

int _rotr(int x, int n) => ((x >> n) | (x << (32 - n))) & 0xffffffff;

List<int> sha256Bytes(List<int> data) {
  final h = [0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19];
  final bitLen = data.length * 8;
  final msg = List<int>.from(data)..add(0x80);
  while (msg.length % 64 != 56) {
    msg.add(0);
  }
  for (var i = 7; i >= 0; i--) {
    msg.add((bitLen >> (i * 8)) & 0xff);
  }
  final w = List<int>.filled(64, 0);
  for (var off = 0; off < msg.length; off += 64) {
    for (var i = 0; i < 16; i++) {
      w[i] = (msg[off + i * 4] << 24) | (msg[off + i * 4 + 1] << 16) | (msg[off + i * 4 + 2] << 8) | msg[off + i * 4 + 3];
    }
    for (var i = 16; i < 64; i++) {
      final s0 = _rotr(w[i - 15], 7) ^ _rotr(w[i - 15], 18) ^ (w[i - 15] >> 3);
      final s1 = _rotr(w[i - 2], 17) ^ _rotr(w[i - 2], 19) ^ (w[i - 2] >> 10);
      w[i] = (w[i - 16] + s0 + w[i - 7] + s1) & 0xffffffff;
    }
    var a = h[0], b = h[1], c = h[2], d = h[3], e = h[4], f = h[5], g = h[6], hh = h[7];
    for (var i = 0; i < 64; i++) {
      final s1 = _rotr(e, 6) ^ _rotr(e, 11) ^ _rotr(e, 25);
      final ch = (e & f) ^ ((~e & 0xffffffff) & g);
      final t1 = (hh + s1 + ch + _k256[i] + w[i]) & 0xffffffff;
      final s0 = _rotr(a, 2) ^ _rotr(a, 13) ^ _rotr(a, 22);
      final maj = (a & b) ^ (a & c) ^ (b & c);
      final t2 = (s0 + maj) & 0xffffffff;
      hh = g; g = f; f = e; e = (d + t1) & 0xffffffff;
      d = c; c = b; b = a; a = (t1 + t2) & 0xffffffff;
    }
    h[0] = (h[0] + a) & 0xffffffff; h[1] = (h[1] + b) & 0xffffffff;
    h[2] = (h[2] + c) & 0xffffffff; h[3] = (h[3] + d) & 0xffffffff;
    h[4] = (h[4] + e) & 0xffffffff; h[5] = (h[5] + f) & 0xffffffff;
    h[6] = (h[6] + g) & 0xffffffff; h[7] = (h[7] + hh) & 0xffffffff;
  }
  final out = <int>[];
  for (final v in h) {
    out.addAll([(v >> 24) & 0xff, (v >> 16) & 0xff, (v >> 8) & 0xff, v & 0xff]);
  }
  return out;
}

String _hex(List<int> bytes) => bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

String hmacSha256Hex(List<int> key, List<int> message) {
  var k = key.length > 64 ? sha256Bytes(key) : List<int>.from(key);
  k = k + List<int>.filled(64 - k.length, 0);
  final inner = sha256Bytes([...k.map((b) => b ^ 0x36), ...message]);
  return _hex(sha256Bytes([...k.map((b) => b ^ 0x5c), ...inner]));
}

// API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com), no trailing slash
final String apiBase = (() {
  final url = Platform.environment['UNSANDBOX_API_URL'] ?? '';
  return url.isEmpty ? 'https://api.unsandbox.com' : url.replaceAll(RegExp(r'/+$'), '');
})();
// Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com), no trailing slash.
// Serves /logs/{source} (partner log access) and /buy-credit?key= (buy credit).
final String portalBase = (() {
  final url = Platform.environment['UNSANDBOX_PORTAL_URL'] ?? '';
  return url.isEmpty ? 'https://unsandbox.com' : url.replaceAll(RegExp(r'/+$'), '');
})();
const String blue = '\x1B[34m';
const String red = '\x1B[31m';
const String green = '\x1B[32m';
const String yellow = '\x1B[33m';
const String reset = '\x1B[0m';
const int languagesCacheTtl = 3600; // 1 hour in seconds

const Map<String, String> extMap = {
  '.py': 'python', '.js': 'javascript', '.mjs': 'javascript', '.cjs': 'javascript',
  '.ts': 'typescript', '.rb': 'ruby', '.php': 'php', '.pl': 'perl', '.pm': 'perl',
  '.raku': 'raku', '.rakumod': 'raku', '.p6': 'raku', '.pl6': 'raku',
  '.sh': 'bash', '.bash': 'bash', '.r': 'r', '.R': 'r', '.lua': 'lua',
  '.go': 'go', '.rs': 'rust', '.c': 'c',
  '.cpp': 'cpp', '.cc': 'cpp', '.cxx': 'cpp',
  '.java': 'java', '.kt': 'kotlin', '.kts': 'kotlin', '.m': 'objc', '.cs': 'csharp',
  '.fs': 'fsharp', '.fsx': 'fsharp', '.hs': 'haskell', '.ml': 'ocaml', '.clj': 'clojure',
  '.scm': 'scheme', '.ss': 'scheme', '.erl': 'erlang', '.ex': 'elixir', '.exs': 'elixir',
  '.jl': 'julia', '.d': 'd', '.nim': 'nim', '.zig': 'zig', '.v': 'v', '.cr': 'crystal',
  '.dart': 'dart', '.groovy': 'groovy',
  '.f': 'fortran', '.f90': 'fortran', '.f95': 'fortran', '.f03': 'fortran', '.f08': 'fortran',
  '.lisp': 'commonlisp', '.cl': 'commonlisp', '.lsp': 'lumbda',
  '.cob': 'cobol', '.cbl': 'cobol', '.tcl': 'tcl', '.awk': 'awk',
  '.pro': 'prolog', '.p': 'prolog', '.4th': 'forth', '.forth': 'forth', '.fth': 'forth',
  '.ps1': 'powershell',
};

class Args {
  String? command;
  String? sourceFile;
  String? apiKey;
  String? publicKey;
  int? account;
  String? network;
  String? targetOs;
  int vcpu = 0;
  bool vcpuSpecified = false;
  List<String> env = [];
  List<String> files = [];
  List<String> filePaths = [];
  bool artifacts = false;
  String? outputDir;
  bool sessionList = false;
  String? sessionShell;
  String? sessionKill;
  String? sessionBoost;
  String? sessionUnboost;
  bool sessionTmux = false;
  bool sessionScreen = false;
  bool serviceList = false;
  bool languagesJson = false;
  String? serviceName;
  String? servicePorts;
  String? serviceDomains;
  String? serviceAddDomain;
  String? serviceRemoveDomain;
  String? serviceSetDomains;
  String? serviceType;
  String? serviceBootstrap;
  String? serviceBootstrapFile;
  String? serviceInfo;
  String? serviceLogs;
  String? serviceTail;
  String? serviceSleep;
  String? serviceWake;
  String? serviceLock;
  String? serviceUnlock;
  String? serviceDestroy;
  String? serviceRedeploy;
  String? serviceResize;
  int serviceResizeVcpu = 0;
  String? serviceExecute;
  String? serviceCommand;
  String? serviceDumpBootstrap;
  String? serviceDumpFile;
  String? serviceUnfreezeOnDemand;
  bool serviceUnfreezeOnDemandEnabled = true;
  bool serviceCreateUnfreezeOnDemand = false;
  String? serviceShowFreezePage;
  bool serviceShowFreezePageEnabled = true;
  String? serviceFork;
  bool serviceNoStart = false;
  String? serviceCron;
  String? serviceCronSet;
  String? serviceCronSchedule;
  String? serviceCronCommand;
  String? serviceCronSync;
  String? serviceCronClear;
  String? serviceMaxUnattended;
  bool serviceJson = false;
  bool keyBuyCredit = false;
  bool keyRotate = false;
  String? keyOtp;
  String? envFile;
  String? envAction;
  String? envTarget;
  // Image command options
  bool imageList = false;
  String? imageInfo;
  String? imageDelete;
  String? imageLock;
  String? imageUnlock;
  String? imagePublish;
  String? imageSourceType;
  String? imageVisibility;
  String? imageVisibilityMode;
  String? imageSpawn;
  String? imageClone;
  String? imageName;
  String? imagePorts;
  String? imageFilter; // owned | shared | public
  String? imageGrant;
  String? imageGrantKey;
  String? imageRevoke;
  String? imageRevokeKey;
  String? imageTrusted;
  String? imageTransfer;
  String? imageTransferKey;
  String? imageDescription;
  // Snapshot command options
  String? snapshot;
  bool snapshotList = false;
  String? snapshotInfo;
  String? snapshotSession;
  String? snapshotService;
  String? snapshotRestore;
  String? snapshotDelete;
  String? snapshotLock;
  String? snapshotUnlock;
  String? snapshotClone;
  String? snapshotCloneType;
  String? snapshotName;
  String? snapshotPorts;
  String? snapshotShell;
  bool snapshotHot = false;
}

Map<String, String>? loadAccountsCSV(String path, int index) {
  try {
    // Refuse symlinks: accounts.csv holds secrets
    if (FileSystemEntity.isLinkSync(path)) return null;
    final file = File(path);
    if (!file.existsSync()) return null;
    final lines = file.readAsLinesSync().where((l) {
      final t = l.trim();
      return t.isNotEmpty && !t.startsWith('#');
    }).toList();
    if (index < 0 || index >= lines.length) return null;
    final parts = lines[index].split(',');
    if (parts.length < 2) return null;
    final pk = parts[0].trim();
    final sk = parts[1].trim();
    if (pk.isEmpty || sk.isEmpty) return null;
    return {'pk': pk, 'sk': sk};
  } catch (e) {
    return null;
  }
}

List<String?> getApiKeys(String? argsKey, {String? argsPublicKey, int? account}) {
  // Tier 1: explicit -p/-k flags
  if (argsPublicKey != null && argsPublicKey.isNotEmpty && argsKey != null && argsKey.isNotEmpty) {
    return [argsPublicKey, argsKey];
  }

  // Tier 2: --account N → accounts.csv row N (bypasses env vars)
  if (account != null) {
    final home = Platform.environment['HOME'] ?? '';
    if (home.isNotEmpty) {
      final fromHome = loadAccountsCSV('$home/.unsandbox/accounts.csv', account);
      if (fromHome != null) return [fromHome['pk'], fromHome['sk']];
    }
    final fromLocal = loadAccountsCSV('./accounts.csv', account);
    if (fromLocal != null) return [fromLocal['pk'], fromLocal['sk']];
    stderr.writeln('${red}Error: --account $account not found in accounts.csv$reset');
    exit(1);
  }

  // Tier 3: env vars
  final envPk = Platform.environment['UNSANDBOX_PUBLIC_KEY'];
  final envSk = Platform.environment['UNSANDBOX_SECRET_KEY'];
  if (envPk != null && envPk.isNotEmpty && envSk != null && envSk.isNotEmpty) {
    return [envPk, envSk];
  }

  // Tier 4: ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env var)
  final home = Platform.environment['HOME'] ?? '';
  final defIndexStr = Platform.environment['UNSANDBOX_ACCOUNT'] ?? '0';
  final defIndex = int.tryParse(defIndexStr) ?? 0;
  if (home.isNotEmpty) {
    final fromHome = loadAccountsCSV('$home/.unsandbox/accounts.csv', defIndex);
    if (fromHome != null) return [fromHome['pk'], fromHome['sk']];
  }

  // Tier 5: ./accounts.csv row 0
  final fromLocal = loadAccountsCSV('./accounts.csv', defIndex);
  if (fromLocal != null) return [fromLocal['pk'], fromLocal['sk']];

  // Legacy UNSANDBOX_API_KEY fallback
  final legacyKey = argsKey ?? Platform.environment['UNSANDBOX_API_KEY'];
  if (legacyKey != null && legacyKey.isNotEmpty) {
    return [legacyKey, null];
  }

  stderr.writeln('${red}Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set$reset');
  exit(1);
}

final RegExp _pathSegmentRe = RegExp(r'^[A-Za-z0-9._-]+$');

/// Validate an ID before interpolating it into a URL path. Rejects null/empty,
/// length > 256, any '..' sequence, and any char outside [A-Za-z0-9._-].
/// Throws an Exception (caught by main) so no request is ever sent.
String validatePathSegment(String? id) {
  if (id == null || id.isEmpty) {
    throw Exception('Invalid ID: must not be empty');
  }
  if (id.length > 256) {
    throw Exception('Invalid ID: exceeds 256 characters');
  }
  if (id.contains('..') || !_pathSegmentRe.hasMatch(id)) {
    throw Exception("Invalid ID: '$id' (allowed: A-Z a-z 0-9 . _ -)");
  }
  return id;
}

final RegExp _asciiDigitsRe = RegExp(r'^[0-9]+$');

/// Parse a comma-separated ports string, enforcing non-empty ASCII-digit tokens in 1..65535.
List<int> parsePorts(String raw) {
  final parts = raw.split(',');
  final ports = <int>[];
  for (final part in parts) {
    final token = part.trim();
    if (!_asciiDigitsRe.hasMatch(token)) {
      stderr.writeln("${red}Error: invalid port '$token' (expected integer in 1..65535)$reset");
      exit(1);
    }
    final port = int.tryParse(token);
    if (port == null || port < 1 || port > 65535) {
      stderr.writeln("${red}Error: invalid port '$token' (expected integer in 1..65535)$reset");
      exit(1);
    }
    ports.add(port);
  }
  if (ports.isEmpty) {
    stderr.writeln("${red}Error: invalid ports list '$raw' (expected comma-separated integers in 1..65535)$reset");
    exit(1);
  }
  return ports;
}

String detectLanguage(String filename) {
  // Compound extensions win over their single-extension suffix (.ts / .cs)
  final lower = filename.toLowerCase();
  if (lower.endsWith('.deno.ts')) return 'deno';
  if (lower.endsWith('.dotnet.cs')) return 'dotnet';
  final dotIndex = filename.lastIndexOf('.');
  if (dotIndex == -1) {
    throw Exception('Cannot detect language: no file extension');
  }
  final ext = filename.substring(dotIndex);
  final lang = extMap[ext];
  if (lang == null) {
    throw Exception('Unsupported file extension: $ext');
  }
  return lang;
}

/// First non-empty string value among [keys] in a JSON object response, or null.
String? firstId(Map<String, dynamic> result, List<String> keys) {
  for (final k in keys) {
    final v = result[k];
    if (v != null) {
      final s = v.toString();
      if (s.isNotEmpty) return s;
    }
  }
  return null;
}

const jobTerminalStatuses = {'completed', 'failed', 'timeout', 'cancelled'};

/// POST /services/:id/execute may answer 202 with only a job_id; poll
/// GET /jobs/:job_id until a terminal status before reading stdout/stderr.
Future<Map<String, dynamic>> awaitServiceExecJob(Map<String, dynamic> result, String publicKey, String? secretKey) async {
  if (result.containsKey('stdout')) return result;
  final jobId = firstId(result, ['job_id']);
  if (jobId == null) return unwrapJobResult(result);
  final path = '/jobs/${validatePathSegment(jobId)}';
  const delaysMs = [300, 450, 700, 900, 650, 1600, 2000];
  var polls = 0;
  final deadline = Stopwatch()..start();
  while (true) {
    if (deadline.elapsed.inSeconds >= 600) {
      throw Exception('Job $jobId did not finish within 600s');
    }
    await Future.delayed(Duration(milliseconds: delaysMs[polls < delaysMs.length ? polls : delaysMs.length - 1]));
    polls++;
    final job = await apiRequestCurl(path, 'GET', null, publicKey, secretKey);
    final status = firstId(job, ['status']);
    if (status != null && jobTerminalStatuses.contains(status)) return unwrapJobResult(job);
  }
}

/// Merge a nested "result" object up to top level when "stdout" is absent.
Map<String, dynamic> unwrapJobResult(Map<String, dynamic> job) {
  if (job.containsKey('stdout')) return job;
  final inner = job['result'];
  if (inner is! Map) return job;
  return <String, dynamic>{...job, ...Map<String, dynamic>.from(inner)};
}

/// Execute code asynchronously. Returns immediately with job_id for polling.
Future<Map<String, dynamic>> executeAsync(
  String language,
  String code, {
  String? publicKey,
  String? secretKey,
  String? networkMode,
  int? vcpu,
  String? targetOs,
  Map<String, String>? env,
  List<Map<String, String>>? inputFiles,
  bool returnArtifact = false,
  int? ttl,
  String? baseUrl,
}) async {
  final keys = (publicKey != null) ? [publicKey, secretKey] : getApiKeys(null);
  final pk = keys[0]!;
  final sk = keys[1];
  final payload = <String, dynamic>{
    'language': language,
    'code': code,
  };
  if (networkMode != null) payload['network_mode'] = networkMode;
  if (vcpu != null && vcpu > 0) payload['vcpu'] = vcpu;
  if (targetOs != null) payload['os'] = targetOs;
  if (env != null && env.isNotEmpty) payload['env'] = env;
  if (inputFiles != null && inputFiles.isNotEmpty) payload['input_files'] = inputFiles;
  if (returnArtifact) payload['return_artifact'] = true;
  if (ttl != null && ttl > 0) payload['ttl'] = ttl;
  return await apiRequestCurl('/execute/async', 'POST', jsonEncode(payload), pk, sk, baseUrl: baseUrl);
}

/// Get status and result of an async execution job.
Future<Map<String, dynamic>> getJob(
  String jobId, {
  String? publicKey,
  String? secretKey,
  String? baseUrl,
}) async {
  final keys = (publicKey != null) ? [publicKey, secretKey] : getApiKeys(null);
  final pk = keys[0]!;
  final sk = keys[1];
  return await apiRequestCurl('/jobs/${validatePathSegment(jobId)}', 'GET', null, pk, sk, baseUrl: baseUrl);
}

/// Cancel a running async execution job.
Future<Map<String, dynamic>> cancelJob(
  String jobId, {
  String? publicKey,
  String? secretKey,
  String? baseUrl,
}) async {
  final keys = (publicKey != null) ? [publicKey, secretKey] : getApiKeys(null);
  final pk = keys[0]!;
  final sk = keys[1];
  return await apiRequestCurl('/jobs/${validatePathSegment(jobId)}', 'DELETE', null, pk, sk, baseUrl: baseUrl);
}

String? getLanguagesCachePath() {
  final home = Platform.environment['HOME'];
  if (home == null || home.isEmpty) return null;
  return '$home/.unsandbox/languages.json';
}

Future<Map<String, dynamic>?> loadLanguagesCache() async {
  final cachePath = getLanguagesCachePath();
  if (cachePath == null) return null;

  if (FileSystemEntity.isLinkSync(cachePath)) return null;
  final cacheFile = File(cachePath);
  if (!await cacheFile.exists()) return null;

  try {
    final content = await cacheFile.readAsString();
    final data = jsonDecode(content) as Map<String, dynamic>;

    final cachedTime = data['timestamp'] as int?;
    if (cachedTime == null) return null;

    final currentTime = DateTime.now().millisecondsSinceEpoch ~/ 1000;

    // Check if cache is still valid (within TTL)
    if (currentTime - cachedTime < languagesCacheTtl) {
      return data;
    }
  } catch (e) {
    // Cache read failed, return null to fetch fresh
  }

  return null;
}

Future<void> saveLanguagesCache(Map<String, dynamic> response) async {
  final cachePath = getLanguagesCachePath();
  if (cachePath == null) return;

  try {
    final cacheFile = File(cachePath);

    // Ensure directory exists (private 0700)
    final cacheDir = cacheFile.parent;
    if (!await cacheDir.exists()) {
      await cacheDir.create(recursive: true);
      if (!Platform.isWindows) await Process.run('chmod', ['700', cacheDir.path]);
    }

    // Extract languages from response
    final languages = response['languages'];
    if (languages == null) return;

    // Build cache JSON with timestamp
    final timestamp = DateTime.now().millisecondsSinceEpoch ~/ 1000;
    final cacheData = {
      'languages': languages,
      'timestamp': timestamp,
    };

    // Refuses symlinks; 0600 O_EXCL temp + rename
    writePrivateAtomic(cacheFile.path, jsonEncode(cacheData));
  } catch (e) {
    // Cache write failed, ignore
  }
}

/// 403 `error` codes that mean "buy credit", not "bad credentials".
const List<String> creditRequiredErrors = [
  'credit_required', 'out_of_credit', 'payment_required', 'insufficient_credit'
];

/// Print a 402 (payment), credit-403 or 429 (rate limit) API error to stderr,
/// matching our C print_http_error. Returns true when [status] was 402, 429,
/// or a 403 whose body says credit is required (or carries a buy-credit URL).
bool printPaymentRateError(int status, String body, [String? retryAfterHeader]) {
  if (status != 402 && status != 403 && status != 429) return false;
  Map<String, dynamic> j = {};
  try {
    final d = jsonDecode(body);
    if (d is Map<String, dynamic>) j = d;
  } catch (_) {}
  String? str(dynamic v) => (v is String && v.isNotEmpty) ? v : null;
  final error = str(j['error']);
  final message = str(j['message']);
  final fund = j['fund'];
  final buyUrl = str(j['buy_credit_url']) ??
      (fund is Map ? str(fund['card_url']) : null) ??
      str(j['topup_url']);
  if (status == 403 && !creditRequiredErrors.contains(error) && buyUrl == null) {
    return false;
  }
  if (status == 402 || status == 403) {
    if (error == 'out_of_credit') {
      stderr.writeln('Error: Out of credit (HTTP $status)');
    } else if (status == 402 && error == 'deep_freeze') {
      stderr.writeln('Error: Account in deep freeze (HTTP 402)');
    } else if (status == 403) {
      stderr.writeln('Error: Credit required (HTTP 403)');
    } else {
      stderr.writeln('Error: Payment required (HTTP 402)');
    }
    final detail = message ?? error;
    if (detail != null) stderr.writeln('  $detail');
    if (buyUrl != null) stderr.writeln('  Buy credit: $buyUrl');
  } else {
    final detail = message ?? error;
    if (detail != null) {
      stderr.writeln('Error: Rate limit exceeded (HTTP 429): $detail');
    } else {
      stderr.writeln('Error: Too many requests (HTTP 429). Please wait and try again.');
    }
    int retry = int.tryParse(retryAfterHeader?.trim() ?? '') ?? 0;
    if (retry <= 0) {
      final ra = j['retry_after_s'] ?? j['retry_after'];
      if (ra is num) retry = ra.toInt();
    }
    if (retry > 0) stderr.writeln('  Retry after $retry seconds.');
    if (buyUrl != null) stderr.writeln('  Buy credit: $buyUrl');
  }
  return true;
}

/// Seconds before a non-streaming curl call gives up (curl --max-time).
const String curlMaxTime = '120';

/// Read the Retry-After value from a curl -D header dump (last response wins).
String? _retryAfterFromHeaderFile(File headerFile) {
  try {
    String? value;
    for (final line in headerFile.readAsLinesSync()) {
      final idx = line.indexOf(':');
      if (idx > 0 && line.substring(0, idx).trim().toLowerCase() == 'retry-after') {
        value = line.substring(idx + 1).trim();
      }
    }
    return value;
  } catch (_) {
    return null;
  }
}

Future<Map<String, dynamic>> apiRequestCurl(String endpoint, String method, String? jsonData, String publicKey, String? secretKey, {String? baseUrl}) async {
  final base = baseUrl ?? apiBase;
  // Private (0700) unpredictable directory; our body + header dump live inside it
  final tempDir = Directory.systemTemp.createTempSync('un_dart_');
  final tempFile = File('${tempDir.path}/request.json');
  final headerFile = File('${tempDir.path}/response.headers');

  try {
    final body = jsonData ?? '';
    if (jsonData != null) {
      await tempFile.writeAsString(jsonData);
    }

    // No -L: redirects are never followed, so HMAC headers cannot leak cross-origin
    final args = ['curl', '-s', '--connect-timeout', '30', '--max-time', curlMaxTime, '-w', '\n%{http_code}', '-D', headerFile.path,
                  '-X', method, '$base$endpoint',
                  '-H', 'Content-Type: application/json'];

    // HMAC (or legacy bearer) auth headers go into a 0600 -K config file
    // inside our private temp dir, never on curl's argv
    final authConfig = _writeCurlHeaderConfig(tempDir, _authHeaders(method, endpoint, body, publicKey, secretKey));
    args.addAll(['-K', authConfig]);

    if (jsonData != null) {
      args.addAll(['--data-binary', '@${tempFile.path}']);
    }

    final result = await Process.run(args[0], args.sublist(1));

    if (result.exitCode != 0) {
      throw Exception('curl failed: ${result.stderr}');
    }

    final output = result.stdout as String;
    final nl = output.lastIndexOf('\n');
    final statusCode = nl >= 0 ? (int.tryParse(output.substring(nl + 1).trim()) ?? 0) : 0;
    final response = nl >= 0 ? output.substring(0, nl) : output;

    if (printPaymentRateError(statusCode, response, _retryAfterFromHeaderFile(headerFile))) {
      exit(1);
    }

    // Check for timestamp authentication errors
    if (response.toLowerCase().contains('timestamp') &&
        (response.contains('401') || response.toLowerCase().contains('expired') || response.toLowerCase().contains('invalid'))) {
      stderr.writeln('${red}Error: Request timestamp expired (must be within 5 minutes of server time)$reset');
      stderr.writeln('${yellow}Your computer\'s clock may have drifted.$reset');
      stderr.writeln('Check your system time and sync with NTP if needed:');
      stderr.writeln('  Linux:   sudo ntpdate -s time.nist.gov');
      stderr.writeln('  macOS:   sudo sntp -sS time.apple.com');
      stderr.writeln('  Windows: w32tm /resync');
      exit(1);
    }

    // Any other non-2xx (400, 401, 404, 409, 5xx) is an error, never a result
    if (statusCode < 200 || statusCode >= 300) {
      String detail = response;
      try {
        final j = jsonDecode(response);
        if (j is Map) {
          final e = j['error'] ?? j['message'];
          if (e is String && e.isNotEmpty) detail = e;
        }
      } catch (_) {}
      throw Exception('HTTP $statusCode - $detail');
    }

    if (response.trim().isEmpty) return <String, dynamic>{};
    final decoded = jsonDecode(response);
    // Bare JSON arrays (e.g. GET /jobs) are wrapped rather than crashing a Map cast
    if (decoded is List) return <String, dynamic>{'items': decoded};
    return decoded as Map<String, dynamic>;
  } finally {
    try { tempDir.deleteSync(recursive: true); } catch (_) {}
  }
}

/// Quote a value for a curl -K config file: every control character
/// (< 0x20, including CR/LF/NUL, and 0x7f) is dropped so a value cannot start
/// a new directive, and backslash / double quote are escaped.
String _curlConfigQuote(String v) {
  final sb = StringBuffer('"');
  for (final r in v.runes) {
    if (r < 0x20 || r == 0x7f) continue;
    if (r == 0x5c || r == 0x22) sb.write('\\');
    sb.writeCharCode(r);
  }
  sb.write('"');
  return sb.toString();
}

/// Authentication (and optional sudo) headers for a curl request. These hold
/// secrets-derived values and must only ever be written to a -K config file.
/// X-Sudo-OTP is sent whenever [sudoOtp] is given; X-Sudo-Challenge whenever
/// [sudoChallenge] is non-empty.
List<String> _authHeaders(String method, String endpoint, String body, String publicKey, String? secretKey,
    {String? sudoOtp, String? sudoChallenge}) {
  final headers = <String>['Authorization: Bearer $publicKey'];
  if (secretKey != null && secretKey.isNotEmpty) {
    final timestamp = (DateTime.now().millisecondsSinceEpoch ~/ 1000).toString();
    // Server verifies HMAC against our path without its query string
    final message = '$timestamp:$method:${endpoint.split('?').first}:$body';
    final signature = hmacSha256Hex(utf8.encode(secretKey), utf8.encode(message));
    headers.add('X-Timestamp: $timestamp');
    headers.add('X-Signature: $signature');
  }
  if (sudoOtp != null) {
    headers.add('X-Sudo-OTP: $sudoOtp');
  }
  if (sudoChallenge != null && sudoChallenge.isNotEmpty) {
    headers.add('X-Sudo-Challenge: $sudoChallenge');
  }
  return headers;
}

/// Write [headers] into a 0600 curl -K config file inside [privateDir] (a
/// 0700 mkdtemp directory the caller removes in its finally block, which
/// guarantees cleanup). Secrets never appear on curl's argv (visible in ps).
/// Returns our config file path.
String _writeCurlHeaderConfig(Directory privateDir, List<String> headers) {
  final path = '${privateDir.path}/headers.cfg';
  final sb = StringBuffer();
  for (final h in headers) {
    sb.write('header = ${_curlConfigQuote(h)}\n');
  }
  writePrivateAtomic(path, sb.toString());
  return path;
}

/// Make authenticated API request returning status code and body
Future<(int, String)> apiRequestCurlWithStatus(String endpoint, String method, String? jsonData, String publicKey, String? secretKey, {String? baseUrl, String? sudoOtp, String? sudoChallenge}) async {
  final base = baseUrl ?? apiBase;
  // Private (0700) unpredictable directory; our body + header dump live inside it
  final tempDir = Directory.systemTemp.createTempSync('un_dart_');
  final tempFile = File('${tempDir.path}/request.json');
  final headerFile = File('${tempDir.path}/response.headers');

  try {
    final body = jsonData ?? '';
    if (jsonData != null) {
      await tempFile.writeAsString(jsonData);
    }

    // No -L: redirects are never followed, so HMAC headers cannot leak cross-origin
    final args = ['curl', '-s', '--connect-timeout', '30', '--max-time', curlMaxTime, '-w', '%{http_code}', '-D', headerFile.path,
                  '-X', method, '$base$endpoint',
                  '-H', 'Content-Type: application/json'];

    // Auth + sudo OTP headers never go on curl's argv (visible in ps): they go
    // into a 0600 curl config file inside our private 0700 temp dir, read via
    // -K and removed with that dir in our finally block.
    final authConfig = _writeCurlHeaderConfig(tempDir, _authHeaders(method, endpoint, body, publicKey, secretKey,
        sudoOtp: sudoOtp, sudoChallenge: sudoChallenge));
    args.addAll(['-K', authConfig]);

    if (jsonData != null) {
      args.addAll(['--data-binary', '@${tempFile.path}']);
    }

    final result = await Process.run(args[0], args.sublist(1));

    if (result.exitCode != 0) {
      throw Exception('curl failed: ${result.stderr}');
    }

    final output = result.stdout as String;

    // Extract status code from end of output (last 3 chars)
    int statusCode = 0;
    String responseBody = output;
    if (output.length >= 3) {
      final codeStr = output.substring(output.length - 3);
      statusCode = int.tryParse(codeStr) ?? 0;
      responseBody = output.substring(0, output.length - 3);
    }

    if (printPaymentRateError(statusCode, responseBody, _retryAfterFromHeaderFile(headerFile))) {
      exit(1);
    }

    return (statusCode, responseBody);
  } finally {
    try { tempDir.deleteSync(recursive: true); } catch (_) {}
  }
}

/// Handle HTTP 428 sudo OTP challenge
/// Returns true if retry succeeded, false otherwise
Future<bool> handleSudoChallenge(String responseBody, String endpoint, String method, String? jsonData, String publicKey, String? secretKey) async {
  // Extract challenge_id from response
  String? challengeId;
  try {
    final resp = jsonDecode(responseBody) as Map<String, dynamic>;
    challengeId = resp['challenge_id'] as String?;
  } catch (e) {
    stderr.writeln('${red}Error: Could not parse challenge response$reset');
    return false;
  }

  if (challengeId == null || challengeId.isEmpty) {
    stderr.writeln('${red}Error: Could not extract challenge_id from response$reset');
    return false;
  }

  // Never read an OTP from piped stdin: refuse rather than hang or
  // consume script input as the code.
  if (!stdinIsTerminal()) {
    stderr.writeln('${red}Error: sudo OTP required but stdin is not a terminal; re-run interactively$reset');
    return false;
  }

  // Prompt user for OTP
  stderr.writeln('${yellow}Confirmation required. Check your email for a one-time code.$reset');
  stderr.write('Enter OTP: ');
  final otp = stdin.readLineSync()?.trim();

  if (otp == null || otp.isEmpty) {
    stderr.writeln('${red}Error: No OTP provided$reset');
    return false;
  }

  // Retry request with sudo headers
  final (statusCode, _) = await apiRequestCurlWithStatus(
    endpoint, method, jsonData, publicKey, secretKey,
    sudoOtp: otp, sudoChallenge: challengeId
  );

  if (statusCode >= 200 && statusCode < 300) {
    return true;
  } else {
    stderr.writeln('${red}Error: OTP verification failed$reset');
    return false;
  }
}

Future<Map<String, dynamic>?> apiRequestTextCurl(String endpoint, String method, String body, String publicKey, String? secretKey) async {
  final tempDir = Directory.systemTemp.createTempSync('un_dart_');
  final tempFile = File('${tempDir.path}/request.txt');
  final headerFile = File('${tempDir.path}/response.headers');

  try {
    await tempFile.writeAsString(body);

    final args = ['curl', '-s', '--connect-timeout', '30', '--max-time', curlMaxTime, '-D', headerFile.path,
                  '-X', method, '$apiBase$endpoint',
                  '-H', 'Content-Type: text/plain'];

    // Auth headers go into a 0600 -K config file in our private temp dir
    final authConfig = _writeCurlHeaderConfig(tempDir, _authHeaders(method, endpoint, body, publicKey, secretKey));
    args.addAll(['-K', authConfig]);

    args.addAll(['--data-binary', '@${tempFile.path}', '-w', '%{http_code}']);

    final result = await Process.run(args[0], args.sublist(1));
    final output = result.stdout as String;

    // Last 3 characters are the status code
    if (output.length >= 3) {
      final statusCode = int.tryParse(output.substring(output.length - 3)) ?? 0;
      final responseBody = output.substring(0, output.length - 3);
      if (printPaymentRateError(statusCode, responseBody, _retryAfterFromHeaderFile(headerFile))) {
        exit(1);
      }
      if (statusCode >= 200 && statusCode < 300) {
        if (responseBody.isNotEmpty) {
          try {
            return jsonDecode(responseBody) as Map<String, dynamic>;
          } catch (e) {
            return {'success': true};
          }
        }
        return {'success': true};
      }
    }
    return null;
  } finally {
    try { tempDir.deleteSync(recursive: true); } catch (_) {}
  }
}

const int maxEnvContentSize = 65536;

Future<String> readEnvFile(String path) async {
  final file = File(path);
  if (!await file.exists()) {
    stderr.writeln('${red}Error: Env file not found: $path$reset');
    exit(1);
  }
  return await file.readAsString();
}

Future<String> buildEnvContent(List<String> envs, String? envFile) async {
  final lines = <String>[];
  lines.addAll(envs);
  if (envFile != null) {
    final content = await readEnvFile(envFile);
    for (final line in content.split('\n')) {
      final trimmed = line.trim();
      if (trimmed.isNotEmpty && !trimmed.startsWith('#')) {
        lines.add(trimmed);
      }
    }
  }
  return lines.join('\n');
}

Future<Map<String, dynamic>> serviceEnvStatus(String serviceId, String publicKey, String? secretKey) async {
  return await apiRequestCurl('/services/${validatePathSegment(serviceId)}/env', 'GET', null, publicKey, secretKey);
}

Future<bool> serviceEnvSet(String serviceId, String envContent, String publicKey, String? secretKey) async {
  if (envContent.length > maxEnvContentSize) {
    stderr.writeln('${red}Error: Env content exceeds maximum size of 64KB$reset');
    return false;
  }
  final result = await apiRequestTextCurl('/services/${validatePathSegment(serviceId)}/env', 'PUT', envContent, publicKey, secretKey);
  return result != null;
}

Future<Map<String, dynamic>> serviceEnvExport(String serviceId, String publicKey, String? secretKey) async {
  return await apiRequestCurl('/services/${validatePathSegment(serviceId)}/env/export', 'POST', '{}', publicKey, secretKey);
}

Future<bool> serviceEnvDelete(String serviceId, String publicKey, String? secretKey) async {
  try {
    await apiRequestCurl('/services/${validatePathSegment(serviceId)}/env', 'DELETE', null, publicKey, secretKey);
    return true;
  } catch (e) {
    return false;
  }
}

Future<Map<String, dynamic>> updateServiceDomains(String serviceId, List<String> domains, String action, String publicKey, String? secretKey) async {
  final key = action.isEmpty ? 'custom_domains' : action;
  if (key != 'custom_domains' && key != 'add' && key != 'remove') {
    throw ArgumentError('action must be custom_domains, add, or remove');
  }
  final payload = {key: domains};
  return await apiRequestCurl('/services/${validatePathSegment(serviceId)}/domains', 'PUT', jsonEncode(payload), publicKey, secretKey);
}

List<int> forkPorts(dynamic ports) {
  final List<dynamic> items;
  if (ports is List) {
    items = ports;
  } else if (ports is String) {
    items = ports.split(',').map((p) => p.trim()).toList();
  } else {
    throw ArgumentError('Invalid ports list: $ports');
  }
  if (items.isEmpty) {
    throw ArgumentError('Invalid ports list: $ports');
  }
  final out = <int>[];
  for (final p in items) {
    if (p is bool) {
      throw ArgumentError('Invalid ports list: $ports');
    }
    int? n;
    if (p is int) {
      n = p;
    } else if (p is String) {
      final token = p.trim();
      if (_asciiDigitsRe.hasMatch(token)) {
        n = int.tryParse(token);
      }
    }
    if (n == null || n < 1 || n > 65535) {
      throw ArgumentError('Invalid ports list: $ports');
    }
    out.add(n);
  }
  return out;
}

Map<String, dynamic> buildForkBody({
  String? name,
  dynamic ports,
  int? vcpu,
  String? network,
  bool? start,
}) {
  final body = <String, dynamic>{};
  if (name != null && name.isNotEmpty) {
    body['name'] = name;
  }
  if (ports != null && ports != '' && !(ports is List && ports.isEmpty)) {
    body['ports'] = forkPorts(ports);
  }
  if (vcpu != null) {
    if (vcpu < 1 || vcpu > 8) {
      throw ArgumentError('vcpu must be an integer 1-8 (got $vcpu)');
    }
    body['vcpu'] = vcpu;
  }
  if (network != null && network.isNotEmpty) {
    if (network != 'zerotrust' && network != 'semitrusted') {
      throw ArgumentError("network must be 'zerotrust' or 'semitrusted' (got '$network')");
    }
    body['network_mode'] = network;
  }
  if (start != null) {
    body['start'] = start;
  }
  return body;
}

Future<Map<String, dynamic>> serviceFork(
  String serviceId, {
  String? name,
  dynamic ports,
  int? vcpu,
  String? network,
  bool? start,
  String? publicKey,
  String? secretKey,
  int? account,
}) async {
  final sid = validatePathSegment(serviceId);
  final body = buildForkBody(name: name, ports: ports, vcpu: vcpu, network: network, start: start);
  final keys = (publicKey != null && publicKey.isNotEmpty)
      ? [publicKey, secretKey]
      : getApiKeys(secretKey, argsPublicKey: publicKey, account: account);
  return await apiRequestCurl('/services/$sid/fork', 'POST', jsonEncode(body), keys[0]!, keys[1]);
}

int? validateMaxUnattended(dynamic maxUnattended) {
  if (maxUnattended == null) return null;
  if (maxUnattended is bool) {
    throw ArgumentError('max_unattended must be an integer between 1 and 100');
  }
  int parsed;
  if (maxUnattended is int) {
    parsed = maxUnattended;
  } else if (maxUnattended is String) {
    final trimmed = maxUnattended.trim();
    if (!RegExp(r'^[0-9]+$').hasMatch(trimmed)) {
      throw ArgumentError('max_unattended must be an integer between 1 and 100');
    }
    final v = int.tryParse(trimmed);
    if (v == null) {
      throw ArgumentError('max_unattended must be an integer between 1 and 100');
    }
    parsed = v;
  } else {
    throw ArgumentError('max_unattended must be an integer between 1 and 100');
  }
  if (parsed < 1 || parsed > 100) {
    throw ArgumentError('max_unattended must be an integer between 1 and 100');
  }
  return parsed;
}

Map<String, dynamic> buildCronSetBody(String schedule, String command, {dynamic maxUnattended}) {
  if (schedule.trim().isEmpty || command.trim().isEmpty) {
    throw ArgumentError('Schedule and command are required');
  }
  final validatedMax = validateMaxUnattended(maxUnattended);
  final body = <String, dynamic>{
    'entries': [
      {'schedule': schedule, 'command': command}
    ],
  };
  if (validatedMax != null) {
    body['max_unattended'] = validatedMax;
  }
  return body;
}

Map<String, dynamic> buildCronSyncBody({dynamic maxUnattended}) {
  final validatedMax = validateMaxUnattended(maxUnattended);
  final body = <String, dynamic>{'sync_crontab': true};
  if (validatedMax != null) {
    body['max_unattended'] = validatedMax;
  }
  return body;
}

Future<Map<String, dynamic>> serviceCronGet(
  String serviceId, {
  String? publicKey,
  String? secretKey,
  int? account,
}) async {
  final sid = validatePathSegment(serviceId);
  final keys = (publicKey != null && publicKey.isNotEmpty)
      ? [publicKey, secretKey]
      : getApiKeys(secretKey, argsPublicKey: publicKey, account: account);
  return await apiRequestCurl('/services/$sid/cron', 'GET', null, keys[0]!, keys[1]);
}

Future<Map<String, dynamic>> serviceCronSet(
  String serviceId,
  String schedule,
  String command, {
  dynamic maxUnattended,
  String? publicKey,
  String? secretKey,
  int? account,
}) async {
  final sid = validatePathSegment(serviceId);
  final body = buildCronSetBody(schedule, command, maxUnattended: maxUnattended);
  final keys = (publicKey != null && publicKey.isNotEmpty)
      ? [publicKey, secretKey]
      : getApiKeys(secretKey, argsPublicKey: publicKey, account: account);
  return await apiRequestCurl('/services/$sid/cron', 'PUT', jsonEncode(body), keys[0]!, keys[1]);
}

Future<Map<String, dynamic>> serviceCronSync(
  String serviceId, {
  dynamic maxUnattended,
  String? publicKey,
  String? secretKey,
  int? account,
}) async {
  final sid = validatePathSegment(serviceId);
  final body = buildCronSyncBody(maxUnattended: maxUnattended);
  final keys = (publicKey != null && publicKey.isNotEmpty)
      ? [publicKey, secretKey]
      : getApiKeys(secretKey, argsPublicKey: publicKey, account: account);
  return await apiRequestCurl('/services/$sid/cron', 'PUT', jsonEncode(body), keys[0]!, keys[1]);
}

Future<Map<String, dynamic>> serviceCronClear(
  String serviceId, {
  String? publicKey,
  String? secretKey,
  int? account,
}) async {
  final sid = validatePathSegment(serviceId);
  final keys = (publicKey != null && publicKey.isNotEmpty)
      ? [publicKey, secretKey]
      : getApiKeys(secretKey, argsPublicKey: publicKey, account: account);
  return await apiRequestCurl('/services/$sid/cron', 'DELETE', null, keys[0]!, keys[1]);
}

void printCronResult(Map<String, dynamic> result, String heading, bool asJson) {
  if (asJson) {
    print(jsonEncode(result));
    return;
  }
  print('$green$heading$reset');
  final sid = result['service_id'] ?? result['id'];
  if (sid != null && sid.toString().isNotEmpty) print('Service ID: $sid');
  final entries = result['entries'];
  if (entries is List) {
    if (entries.isEmpty) {
      print('Entries: (none)');
    } else {
      print('Entries (${entries.length}):');
      for (final item in entries) {
        if (item is Map) {
          print('  ${item['schedule'] ?? ''}  ${item['command'] ?? ''}');
        } else {
          print('  $item');
        }
      }
    }
  }
  if (result['next_run'] != null) print('Next run: ${result['next_run']}');
  if (result['unattended_runs'] != null) print('Unattended runs: ${result['unattended_runs']}');
  if (result['max_unattended'] != null) print('Max unattended: ${result['max_unattended']}');
  if (result['paused'] != null) print('Paused: ${result['paused']}');
  if (result['status'] != null) print('Status: ${result['status']}');
  if (result['message'] != null) print('Message: ${result['message']}');
}

void printForkResult(Map<String, dynamic> result, String sourceId, bool asJson) {
  if (asJson) {
    print(jsonEncode(result));
    return;
  }
  final svc = (result['service'] is Map<String, dynamic>)
      ? result['service'] as Map<String, dynamic>
      : result;
  print('${green}Service forked$reset');
  final sid = svc['id'] ?? svc['service_id'];
  if (sid != null && sid.toString().isNotEmpty) print('Service ID: $sid');
  final name = svc['name'];
  if (name != null && name.toString().isNotEmpty) print('Name: $name');
  final from = svc['forked_from'] ?? result['forked_from'] ?? sourceId;
  print('Forked from: $from');
  final state = svc['state'] ?? svc['status'];
  if (state != null && state.toString().isNotEmpty) print('State: $state');
  final url = svc['url'];
  if (url != null && url.toString().isNotEmpty) print('URL: $url');
  final forkMs = svc['fork_ms'] ?? result['fork_ms'];
  if (forkMs != null) print('Fork time: $forkMs ms');
}

Future<void> cmdServiceEnv(Args args) async {
  final keys = getApiKeys(args.apiKey, argsPublicKey: args.publicKey, account: args.account);
  final publicKey = keys[0]!;
  final secretKey = keys[1];
  final action = args.envAction;
  final target = args.envTarget;

  switch (action) {
    case 'status':
      if (target == null) {
        stderr.writeln('${red}Error: service env status requires service ID$reset');
        exit(1);
      }
      final result = await serviceEnvStatus(target, publicKey, secretKey);
      final hasVault = result['has_vault'] as bool? ?? false;
      if (hasVault) {
        print('${green}Vault: configured$reset');
        final envCount = result['env_count'];
        if (envCount != null) print('Variables: $envCount');
        final updatedAt = result['updated_at'];
        if (updatedAt != null) print('Updated: $updatedAt');
      } else {
        print('${yellow}Vault: not configured$reset');
      }
      break;
    case 'set':
      if (target == null) {
        stderr.writeln('${red}Error: service env set requires service ID$reset');
        exit(1);
      }
      if (args.env.isEmpty && args.envFile == null) {
        stderr.writeln('${red}Error: service env set requires -e or --env-file$reset');
        exit(1);
      }
      final envContent = await buildEnvContent(args.env, args.envFile);
      if (await serviceEnvSet(target, envContent, publicKey, secretKey)) {
        print('${green}Vault updated for service $target$reset');
      } else {
        stderr.writeln('${red}Error: Failed to update vault$reset');
        exit(1);
      }
      break;
    case 'export':
      if (target == null) {
        stderr.writeln('${red}Error: service env export requires service ID$reset');
        exit(1);
      }
      final result = await serviceEnvExport(target, publicKey, secretKey);
      final content = (result['env'] ?? result['content']) as String?;
      if (content != null) stdout.write(content);
      break;
    case 'delete':
      if (target == null) {
        stderr.writeln('${red}Error: service env delete requires service ID$reset');
        exit(1);
      }
      if (await serviceEnvDelete(target, publicKey, secretKey)) {
        print('${green}Vault deleted for service $target$reset');
      } else {
        stderr.writeln('${red}Error: Failed to delete vault$reset');
        exit(1);
      }
      break;
    default:
      stderr.writeln('${red}Error: Unknown env action: $action$reset');
      stderr.writeln('Usage: dart un.dart service env <status|set|export|delete> <service_id>');
      exit(1);
  }
}

Future<void> cmdExecute(Args args) async {
  final keys = getApiKeys(args.apiKey, argsPublicKey: args.publicKey, account: args.account);
  final publicKey = keys[0]!;
  final secretKey = keys[1];
  final code = await File(args.sourceFile!).readAsString();
  final language = detectLanguage(args.sourceFile!);

  final payload = <String, dynamic>{
    'language': language,
    'code': code,
  };

  if (args.env.isNotEmpty) {
    final envVars = <String, String>{};
    for (final e in args.env) {
      final parts = e.split('=');
      if (parts.length == 2) {
        envVars[parts[0]] = parts[1];
      }
    }
    if (envVars.isNotEmpty) {
      payload['env'] = envVars;
    }
  }

  if (args.files.isNotEmpty || args.filePaths.isNotEmpty) {
    payload['input_files'] = await buildInputFiles(args.files, args.filePaths);
  }

  if (args.artifacts) {
    payload['return_artifact'] = true;
  }
  if (args.network != null) {
    payload['network_mode'] = args.network;
  }
  if (args.targetOs != null) {
    payload['os'] = args.targetOs;
  }
  if (args.vcpu > 0) {
    payload['vcpu'] = args.vcpu;
  }

  // HTTP 202 answers with only a job_id: poll until terminal
  final result = await awaitServiceExecJob(
      await apiRequestCurl('/execute', 'POST', jsonEncode(payload), publicKey, secretKey),
      publicKey, secretKey);

  final stdoutText = result['stdout'] as String?;
  final stderrText = result['stderr'] as String?;

  if (stdoutText != null && stdoutText.isNotEmpty) {
    stdout.write('$blue$stdoutText$reset');
  }
  if (stderrText != null && stderrText.isNotEmpty) {
    stderr.write('$red$stderrText$reset');
  }

  if (args.artifacts && result.containsKey('artifacts')) {
    final artifacts = result['artifacts'] as List;
    final outDir = args.outputDir ?? '.';
    await Directory(outDir).create(recursive: true);
    for (final artifact in artifacts) {
      final artifactMap = artifact as Map<String, dynamic>;
      final rawName = artifactMap['filename'];
      final filename = rawName is String ? rawName : null;
      if (!isSafeArtifactFilename(filename)) {
        stderr.writeln("${red}Error: refusing unsafe artifact filename '${filename ?? '(null)'}'$reset");
        exit(1);
      }
      final content = base64Decode(artifactMap['content_base64'] as String);
      final path = '$outDir/$filename';
      try {
        // Refuse symlinks; atomic temp + rename, owner-only rwx (0700)
        writePrivateAtomicBytes(path, content, mode: '700');
      } catch (e) {
        stderr.writeln('${red}Error: could not write artifact $path: $e$reset');
        exit(1);
      }
      stderr.writeln('${green}Saved: $path$reset');
    }
  }

  final rawCode = result['exit_code'];
  int exitCode;
  if (rawCode == null) {
    exitCode = 0;
  } else if (rawCode is int) {
    exitCode = rawCode;
  } else if (rawCode is num) {
    exitCode = rawCode == rawCode.truncateToDouble() ? rawCode.toInt() : 1;
  } else {
    exitCode = int.tryParse(rawCode.toString().trim()) ?? 1;
  }
  final jobStatus = result['status'];
  if (exitCode == 0 &&
      (jobStatus == 'failed' || jobStatus == 'timeout' || jobStatus == 'cancelled')) {
    exitCode = 1;
  }
  final finalExit = exitCode == 0 ? 0 : (exitCode >= 1 && exitCode <= 255 ? exitCode : 1);
  exit(finalExit);
}

Future<void> cmdSession(Args args) async {
  final keys = getApiKeys(args.apiKey, argsPublicKey: args.publicKey, account: args.account);
  final publicKey = keys[0]!;
  final secretKey = keys[1];

  if (args.sessionList) {
    final result = await apiRequestCurl('/sessions', 'GET', null, publicKey, secretKey);
    final sessions = result['sessions'] as List? ?? [];
    if (sessions.isEmpty) {
      print('No active sessions');
    } else {
      print('${'ID'.padRight(40)} ${'Shell'.padRight(10)} ${'Status'.padRight(10)} Created');
      for (final s in sessions) {
        final session = s as Map<String, dynamic>;
        print('${(session['id'] ?? 'N/A').toString().padRight(40)} ${(session['shell'] ?? 'N/A').toString().padRight(10)} ${(session['status'] ?? 'N/A').toString().padRight(10)} ${session['created_at'] ?? 'N/A'}');
      }
    }
    return;
  }

  if (args.sessionKill != null) {
    final endpoint = '/sessions/${validatePathSegment(args.sessionKill)}';
    final (statusCode, responseBody) = await apiRequestCurlWithStatus(endpoint, 'DELETE', null, publicKey, secretKey);
    if (statusCode == 428) {
      if (await handleSudoChallenge(responseBody, endpoint, 'DELETE', null, publicKey, secretKey)) {
        print('${green}Session terminated: ${args.sessionKill}$reset');
      } else {
        stderr.writeln('${red}Error: Failed to terminate session (OTP verification failed)$reset');
        exit(1);
      }
    } else if (statusCode >= 200 && statusCode < 300) {
      print('${green}Session terminated: ${args.sessionKill}$reset');
    } else {
      stderr.writeln('${red}Error: Failed to terminate session (HTTP $statusCode)$reset');
      exit(1);
    }
    return;
  }

  if (args.sessionBoost != null) {
    final vcpu = args.vcpuSpecified ? args.vcpu : 2;
    if (vcpu < 1 || vcpu > 8) {
      stderr.writeln('${red}Error: vCPU must be between 1 and 8$reset');
      exit(1);
    }
    await sessionBoost(args.sessionBoost!, vcpu, publicKey, secretKey);
    return;
  }

  if (args.sessionUnboost != null) {
    await sessionUnboost(args.sessionUnboost!, publicKey, secretKey);
    return;
  }

  if (args.snapshot != null) {
    final sessionId = validatePathSegment(args.snapshot);
    final payload = <String, dynamic>{
      'hot': args.snapshotHot,
    };
    if (args.snapshotName != null) {
      payload['name'] = args.snapshotName;
    }
    final result = await apiRequestCurl('/sessions/$sessionId/snapshot', 'POST', jsonEncode(payload), publicKey, secretKey);
    print('${green}Snapshot created$reset');
    print(jsonEncode(result));
    return;
  }

  if (args.serviceSleep != null) {
    await apiRequestCurl('/sessions/${validatePathSegment(args.serviceSleep)}/freeze', 'POST', null, publicKey, secretKey);
    print('${green}Session frozen: ${args.serviceSleep}$reset');
    return;
  }

  if (args.serviceWake != null) {
    await apiRequestCurl('/sessions/${validatePathSegment(args.serviceWake)}/unfreeze', 'POST', null, publicKey, secretKey);
    print('${green}Session unfreezing: ${args.serviceWake}$reset');
    return;
  }

  final payload = <String, dynamic>{
    'shell': args.sessionShell ?? 'bash',
  };
  if (args.network != null) {
    payload['network_mode'] = args.network;
  }
  if (args.targetOs != null) {
    payload['os'] = args.targetOs;
  }
  if (args.vcpu > 0) {
    payload['vcpu'] = args.vcpu;
  }
  if (args.sessionTmux) {
    payload['multiplexer'] = 'tmux';
  } else if (args.sessionScreen) {
    payload['multiplexer'] = 'screen';
  }

  // Add input files
  if (args.files.isNotEmpty || args.filePaths.isNotEmpty) {
    payload['input_files'] = await buildInputFiles(args.files, args.filePaths);
  }

  print('${yellow}Creating session...$reset');
  final result = await apiRequestCurl('/sessions', 'POST', jsonEncode(payload), publicKey, secretKey);
  print('${green}Session created: ${firstId(result, ['session_id', 'id']) ?? 'N/A'}$reset');
  print('${yellow}(Interactive sessions require WebSocket - use un2 for full support)$reset');
}

Future<void> cmdService(Args args) async {
  var forkCronCount = 0;
  if (args.serviceFork != null) forkCronCount++;
  if (args.serviceCron != null) forkCronCount++;
  if (args.serviceCronSet != null) forkCronCount++;
  if (args.serviceCronSync != null) forkCronCount++;
  if (args.serviceCronClear != null) forkCronCount++;
  if (forkCronCount > 1) {
    stderr.writeln('${red}Error: --fork, --cron, --cron-set, --cron-sync, and --cron-clear are mutually exclusive$reset');
    exit(2);
  }
  int? parsedMaxUnattended;
  if (args.serviceMaxUnattended != null) {
    if (args.serviceCronSet == null && args.serviceCronSync == null) {
      stderr.writeln('${red}Error: --max-unattended applies only to --cron-set or --cron-sync$reset');
      exit(2);
    }
    try {
      parsedMaxUnattended = validateMaxUnattended(args.serviceMaxUnattended);
    } on ArgumentError catch (e) {
      stderr.writeln('${red}Error: ${e.message}$reset');
      exit(2);
    }
  }
  if (args.serviceNoStart && args.serviceFork == null) {
    stderr.writeln('${red}Error: --no-start applies to --fork$reset');
    exit(2);
  }
  if (args.serviceCron != null || args.serviceCronSet != null || args.serviceCronSync != null || args.serviceCronClear != null) {
    final targetId = args.serviceCron ?? args.serviceCronSet ?? args.serviceCronSync ?? args.serviceCronClear!;
    try {
      validatePathSegment(targetId);
      if (args.serviceCronSet != null) {
        buildCronSetBody(args.serviceCronSchedule ?? '', args.serviceCronCommand ?? '', maxUnattended: parsedMaxUnattended);
      } else if (args.serviceCronSync != null) {
        buildCronSyncBody(maxUnattended: parsedMaxUnattended);
      }
    } on ArgumentError catch (e) {
      stderr.writeln('${red}Error: ${e.message}$reset');
      exit(2);
    }
    final cronKeys = getApiKeys(args.apiKey, argsPublicKey: args.publicKey, account: args.account);
    final cronPk = cronKeys[0]!;
    final cronSk = cronKeys[1];
    if (args.serviceCron != null) {
      final result = await serviceCronGet(args.serviceCron!, publicKey: cronPk, secretKey: cronSk);
      printCronResult(result, 'Service cron', args.serviceJson);
    } else if (args.serviceCronSet != null) {
      final result = await serviceCronSet(
        args.serviceCronSet!,
        args.serviceCronSchedule!,
        args.serviceCronCommand!,
        maxUnattended: parsedMaxUnattended,
        publicKey: cronPk,
        secretKey: cronSk,
      );
      printCronResult(result, 'Service cron updated', args.serviceJson);
    } else if (args.serviceCronSync != null) {
      final result = await serviceCronSync(
        args.serviceCronSync!,
        maxUnattended: parsedMaxUnattended,
        publicKey: cronPk,
        secretKey: cronSk,
      );
      printCronResult(result, 'Service cron synced', args.serviceJson);
    } else {
      final result = await serviceCronClear(args.serviceCronClear!, publicKey: cronPk, secretKey: cronSk);
      printCronResult(result, 'Service cron cleared', args.serviceJson);
    }
    return;
  }
  final keys = getApiKeys(args.apiKey, argsPublicKey: args.publicKey, account: args.account);
  final publicKey = keys[0]!;
  final secretKey = keys[1];

  // Handle env subcommand
  if (args.envAction != null) {
    await cmdServiceEnv(args);
    return;
  }

  if (args.serviceList) {
    final result = await apiRequestCurl('/services', 'GET', null, publicKey, secretKey);
    final services = result['services'] as List? ?? [];
    if (services.isEmpty) {
      print('No services');
    } else {
      print('${'ID'.padRight(20)} ${'Name'.padRight(15)} ${'Status'.padRight(10)} ${'Ports'.padRight(15)} Domains');
      for (final s in services) {
        final service = s as Map<String, dynamic>;
        final ports = (service['ports'] as List?)?.join(',') ?? '';
        final domains = ((service['custom_domains'] ?? service['domains']) as List?)?.join(',') ?? '';
        print('${(service['id'] ?? 'N/A').toString().padRight(20)} ${(service['name'] ?? 'N/A').toString().padRight(15)} ${(service['status'] ?? 'N/A').toString().padRight(10)} ${ports.padRight(15)} $domains');
      }
    }
    return;
  }

  if (args.serviceInfo != null) {
    final result = await apiRequestCurl('/services/${validatePathSegment(args.serviceInfo)}', 'GET', null, publicKey, secretKey);
    print(jsonEncode(result));
    return;
  }

  if (args.serviceLogs != null) {
    final result = await apiRequestCurl('/services/${validatePathSegment(args.serviceLogs)}/logs?all=true', 'GET', null, publicKey, secretKey);
    print(result['log'] ?? result['logs'] ?? '');
    return;
  }

  if (args.serviceTail != null) {
    final result = await apiRequestCurl('/services/${validatePathSegment(args.serviceTail)}/logs', 'GET', null, publicKey, secretKey);
    print(result['log'] ?? result['logs'] ?? '');
    return;
  }

  if (args.serviceSleep != null) {
    await apiRequestCurl('/services/${validatePathSegment(args.serviceSleep)}/freeze', 'POST', null, publicKey, secretKey);
    print('${green}Service frozen: ${args.serviceSleep}$reset');
    return;
  }

  if (args.serviceWake != null) {
    await apiRequestCurl('/services/${validatePathSegment(args.serviceWake)}/unfreeze', 'POST', null, publicKey, secretKey);
    print('${green}Service unfreezing: ${args.serviceWake}$reset');
    return;
  }

  if (args.serviceLock != null) {
    await serviceLock(args.serviceLock!, publicKey, secretKey);
    return;
  }

  if (args.serviceUnlock != null) {
    await serviceUnlock(args.serviceUnlock!, publicKey, secretKey);
    return;
  }

  if (args.serviceUnfreezeOnDemand != null) {
    final payload = {'unfreeze_on_demand': args.serviceUnfreezeOnDemandEnabled};
    await apiRequestCurl('/services/${validatePathSegment(args.serviceUnfreezeOnDemand)}', 'PATCH', jsonEncode(payload), publicKey, secretKey);
    final status = args.serviceUnfreezeOnDemandEnabled ? 'enabled' : 'disabled';
    print('${green}Unfreeze-on-demand $status for service: ${args.serviceUnfreezeOnDemand}$reset');
    return;
  }

  if (args.serviceShowFreezePage != null) {
    final payload = {'show_freeze_page': args.serviceShowFreezePageEnabled};
    await apiRequestCurl('/services/${validatePathSegment(args.serviceShowFreezePage)}', 'PATCH', jsonEncode(payload), publicKey, secretKey);
    final status = args.serviceShowFreezePageEnabled ? 'enabled' : 'disabled';
    print('${green}Show-freeze-page $status for service: ${args.serviceShowFreezePage}$reset');
    return;
  }

  if (args.serviceDestroy != null) {
    final (statusCode, responseBody) = await apiRequestCurlWithStatus('/services/${validatePathSegment(args.serviceDestroy)}', 'DELETE', null, publicKey, secretKey);
    if (statusCode == 428) {
      if (await handleSudoChallenge(responseBody, '/services/${validatePathSegment(args.serviceDestroy)}', 'DELETE', null, publicKey, secretKey)) {
        print('${green}Service destroyed: ${args.serviceDestroy}$reset');
      } else {
        stderr.writeln('${red}Error: Failed to destroy service (OTP verification failed)$reset');
        exit(1);
      }
    } else if (statusCode >= 200 && statusCode < 300) {
      print('${green}Service destroyed: ${args.serviceDestroy}$reset');
    } else {
      stderr.writeln('${red}Error: Failed to destroy service (HTTP $statusCode)$reset');
      exit(1);
    }
    return;
  }

  if (args.serviceRedeploy != null) {
    final payload = <String, dynamic>{};
    if (args.serviceBootstrap != null) {
      payload['bootstrap'] = args.serviceBootstrap;
    }
    if (args.serviceBootstrapFile != null) {
      final file = File(args.serviceBootstrapFile!);
      if (await file.exists()) {
        payload['bootstrap_content'] = await file.readAsString();
      } else {
        stderr.writeln('${red}Error: Bootstrap file not found: ${args.serviceBootstrapFile}$reset');
        exit(1);
      }
    }
    if (args.files.isNotEmpty || args.filePaths.isNotEmpty) {
      payload['input_files'] = await buildInputFiles(args.files, args.filePaths);
    }
    await apiRequestCurl('/services/${validatePathSegment(args.serviceRedeploy)}/redeploy', 'POST', jsonEncode(payload), publicKey, secretKey);
    print('${green}Service redeploying: ${args.serviceRedeploy}$reset');
    return;
  }

  if (args.snapshot != null) {
    final serviceId = validatePathSegment(args.snapshot);
    final payload = <String, dynamic>{
      'hot': args.snapshotHot,
    };
    if (args.snapshotName != null) {
      payload['name'] = args.snapshotName;
    }
    final result = await apiRequestCurl('/services/$serviceId/snapshot', 'POST', jsonEncode(payload), publicKey, secretKey);
    print('${green}Snapshot created$reset');
    print(jsonEncode(result));
    return;
  }

  if (args.serviceResize != null) {
    if (args.serviceResizeVcpu < 1 || args.serviceResizeVcpu > 8) {
      stderr.writeln('${red}Error: --vcpu must be between 1 and 8$reset');
      exit(1);
    }
    final payload = {'vcpu': args.serviceResizeVcpu};
    await apiRequestCurl('/services/${validatePathSegment(args.serviceResize)}', 'PATCH', jsonEncode(payload), publicKey, secretKey);
    final ram = args.serviceResizeVcpu * 2;
    print('${green}Service resized to ${args.serviceResizeVcpu} vCPU, $ram GB RAM$reset');
    return;
  }

  if (args.serviceAddDomain != null || args.serviceRemoveDomain != null || args.serviceSetDomains != null) {
    final targetId = args.serviceAddDomain ?? args.serviceRemoveDomain ?? args.serviceSetDomains!;
    final flag = args.serviceAddDomain != null
        ? '--add-domain'
        : (args.serviceRemoveDomain != null ? '--remove-domain' : '--set-domains');
    final action = args.serviceAddDomain != null
        ? 'add'
        : (args.serviceRemoveDomain != null ? 'remove' : 'custom_domains');
    if (args.serviceDomains == null) {
      stderr.writeln('${red}Error: --domains required with $flag$reset');
      exit(1);
    }
    final domainList = args.serviceDomains!.split(',').map((d) => d.trim()).where((d) => d.isNotEmpty).toList();
    if (action != 'custom_domains' && domainList.isEmpty) {
      stderr.writeln('${red}Error: --domains requires at least one domain with $flag$reset');
      exit(1);
    }
    final result = await updateServiceDomains(targetId, domainList, action, publicKey, secretKey);
    print('${green}Service domains updated: $targetId$reset');
    print(jsonEncode(result));
    return;
  }

  if (args.serviceExecute != null) {
    final payload = <String, dynamic>{
      'command': args.serviceCommand,
    };
    final result = await awaitServiceExecJob(
        await apiRequestCurl('/services/${validatePathSegment(args.serviceExecute)}/execute', 'POST', jsonEncode(payload), publicKey, secretKey),
        publicKey, secretKey);
    final stdoutText = result['stdout'] as String?;
    final stderrText = result['stderr'] as String?;
    if (stdoutText != null && stdoutText.isNotEmpty) {
      stdout.write('$blue$stdoutText$reset');
    }
    if (stderrText != null && stderrText.isNotEmpty) {
      stderr.write('$red$stderrText$reset');
    }
    final exitCode = result['exit_code'];
    var rc = (exitCode is num) ? exitCode.toInt() : 0;
    final status = result['status']?.toString();
    if (rc == 0 && (status == 'failed' || status == 'timeout' || status == 'cancelled')) {
      rc = 1;
    }
    if (rc != 0) {
      exit(rc > 0 && rc < 256 ? rc : 1);
    }
    return;
  }

  if (args.serviceDumpBootstrap != null) {
    stderr.writeln('Fetching bootstrap script from ${args.serviceDumpBootstrap}...');
    final payload = <String, dynamic>{
      'command': 'cat /tmp/bootstrap.sh',
    };
    final result = await awaitServiceExecJob(
        await apiRequestCurl('/services/${validatePathSegment(args.serviceDumpBootstrap)}/execute', 'POST', jsonEncode(payload), publicKey, secretKey),
        publicKey, secretKey);

    final bootstrap = result['stdout'] as String?;
    if (bootstrap != null && bootstrap.isNotEmpty) {
      if (args.serviceDumpFile != null) {
        try {
          // Refuse symlinks; atomic temp + rename, owner-only rwx (0700)
          writePrivateAtomic(args.serviceDumpFile!, bootstrap, mode: '700');
          print('Bootstrap saved to ${args.serviceDumpFile}');
        } catch (e) {
          stderr.writeln('${red}Error: Could not write to ${args.serviceDumpFile}: $e$reset');
          exit(1);
        }
      } else {
        stdout.write(bootstrap);
      }
    } else {
      stderr.writeln('${red}Error: Failed to fetch bootstrap (service not running or no bootstrap file)$reset');
      exit(1);
    }
    return;
  }

  if (args.serviceFork != null) {
    final result = await serviceFork(
      args.serviceFork!,
      name: args.serviceName,
      ports: args.servicePorts != null ? forkPorts(args.servicePorts!) : null,
      vcpu: args.vcpuSpecified ? args.vcpu : null,
      network: args.network,
      start: args.serviceNoStart ? false : null,
      publicKey: publicKey,
      secretKey: secretKey,
    );
    printForkResult(result, args.serviceFork!, args.serviceJson);
    return;
  }

  if (args.serviceName != null) {
    final payload = <String, dynamic>{
      'name': args.serviceName!,
    };
    if (args.servicePorts != null) {
      payload['ports'] = parsePorts(args.servicePorts!);
    }
    if (args.serviceDomains != null) {
      final domains = args.serviceDomains!.split(',').map((d) => d.trim()).where((d) => d.isNotEmpty).toList();
      if (domains.isNotEmpty) payload['custom_domains'] = domains;
    }
    if (args.serviceType != null) {
      payload['service_type'] = args.serviceType;
    }
    if (args.serviceBootstrap != null) {
      payload['bootstrap'] = args.serviceBootstrap;
    }
    if (args.serviceBootstrapFile != null) {
      final file = File(args.serviceBootstrapFile!);
      if (await file.exists()) {
        payload['bootstrap_content'] = await file.readAsString();
      } else {
        stderr.writeln('${red}Error: Bootstrap file not found: ${args.serviceBootstrapFile}$reset');
        exit(1);
      }
    }
    if (args.network != null) {
      payload['network_mode'] = args.network;
    }
    if (args.targetOs != null) {
      payload['os'] = args.targetOs;
    }
    if (args.vcpu > 0) {
      payload['vcpu'] = args.vcpu;
    }
    if (args.serviceCreateUnfreezeOnDemand) {
      payload['unfreeze_on_demand'] = true;
    }

    // Add input files
    if (args.files.isNotEmpty || args.filePaths.isNotEmpty) {
      payload['input_files'] = await buildInputFiles(args.files, args.filePaths);
    }

    final result = await apiRequestCurl('/services', 'POST', jsonEncode(payload), publicKey, secretKey);
    final serviceId = firstId(result, ['service_id', 'id']);
    print('${green}Service created: ${serviceId ?? 'N/A'}$reset');
    print('Name: ${result['name'] ?? 'N/A'}');
    if (result.containsKey('url')) {
      print('URL: ${result['url']}');
    }

    // Auto-set vault if env vars were provided
    if (serviceId != null && (args.env.isNotEmpty || args.envFile != null)) {
      final envContent = await buildEnvContent(args.env, args.envFile);
      if (envContent.isNotEmpty) {
        if (await serviceEnvSet(serviceId, envContent, publicKey, secretKey)) {
          print('${green}Vault configured with environment variables$reset');
        } else {
          print('${yellow}Warning: Failed to set vault$reset');
        }
      }
    }
    return;
  }

  stderr.writeln('${red}Error: Specify --name to create a service, or use --list, --info, etc.$reset');
  exit(1);
}

Future<void> cmdLanguages(Args args) async {
  final keys = getApiKeys(args.apiKey, argsPublicKey: args.publicKey, account: args.account);
  final publicKey = keys[0]!;
  final secretKey = keys[1];

  // Try to load from cache first
  var cachedData = await loadLanguagesCache();
  Map<String, dynamic> result;

  if (cachedData != null) {
    result = cachedData;
  } else {
    // Fetch from API
    result = await apiRequestCurl('/languages', 'GET', null, publicKey, secretKey);

    // Save to cache
    await saveLanguagesCache(result);
  }

  final languages = result['languages'] as List? ?? [];

  if (args.languagesJson) {
    // JSON output: print as array
    print(jsonEncode(languages));
  } else {
    // Default: one language per line
    for (final lang in languages) {
      print(lang.toString());
    }
  }
}

Future<void> cmdImage(Args args) async {
  final keys = getApiKeys(args.apiKey, argsPublicKey: args.publicKey, account: args.account);
  final publicKey = keys[0]!;
  final secretKey = keys[1];

  if (args.imageGrant != null) {
    await imageGrantAccess(args.imageGrant!, args.imageGrantKey!, publicKey, secretKey);
    return;
  }

  if (args.imageRevoke != null) {
    await imageRevokeAccess(args.imageRevoke!, args.imageRevokeKey!, publicKey, secretKey);
    return;
  }

  if (args.imageTrusted != null) {
    await imageListTrusted(args.imageTrusted!, publicKey, secretKey);
    return;
  }

  if (args.imageTransfer != null) {
    await imageTransfer(args.imageTransfer!, args.imageTransferKey!, publicKey, secretKey);
    return;
  }

  if (args.imageList || args.imageFilter != null) {
    final filter = args.imageFilter;
    if (filter != null && filter != 'owned' && filter != 'shared' && filter != 'public') {
      stderr.writeln('${red}Error: invalid image filter: $filter$reset');
      exit(1);
    }
    final endpoint = filter == null ? '/images' : '/images/$filter';
    final result = await apiRequestCurl(endpoint, 'GET', null, publicKey, secretKey);
    print(jsonEncode(result));
    return;
  }

  if (args.imageInfo != null) {
    final result = await apiRequestCurl('/images/${validatePathSegment(args.imageInfo)}', 'GET', null, publicKey, secretKey);
    print(jsonEncode(result));
    return;
  }

  if (args.imageDelete != null) {
    final (statusCode, responseBody) = await apiRequestCurlWithStatus('/images/${validatePathSegment(args.imageDelete)}', 'DELETE', null, publicKey, secretKey);
    if (statusCode == 428) {
      if (await handleSudoChallenge(responseBody, '/images/${validatePathSegment(args.imageDelete)}', 'DELETE', null, publicKey, secretKey)) {
        print('${green}Image deleted: ${args.imageDelete}$reset');
      } else {
        stderr.writeln('${red}Error: Failed to delete image (OTP verification failed)$reset');
        exit(1);
      }
    } else if (statusCode >= 200 && statusCode < 300) {
      print('${green}Image deleted: ${args.imageDelete}$reset');
    } else {
      stderr.writeln('${red}Error: Failed to delete image (HTTP $statusCode)$reset');
      exit(1);
    }
    return;
  }

  if (args.imageLock != null) {
    await apiRequestCurl('/images/${validatePathSegment(args.imageLock)}/lock', 'POST', null, publicKey, secretKey);
    print('${green}Image locked: ${args.imageLock}$reset');
    return;
  }

  if (args.imageUnlock != null) {
    final (statusCode, responseBody) = await apiRequestCurlWithStatus('/images/${validatePathSegment(args.imageUnlock)}/unlock', 'POST', null, publicKey, secretKey);
    if (statusCode == 428) {
      if (await handleSudoChallenge(responseBody, '/images/${validatePathSegment(args.imageUnlock)}/unlock', 'POST', null, publicKey, secretKey)) {
        print('${green}Image unlocked: ${args.imageUnlock}$reset');
      } else {
        stderr.writeln('${red}Error: Failed to unlock image (OTP verification failed)$reset');
        exit(1);
      }
    } else if (statusCode >= 200 && statusCode < 300) {
      print('${green}Image unlocked: ${args.imageUnlock}$reset');
    } else {
      stderr.writeln('${red}Error: Failed to unlock image (HTTP $statusCode)$reset');
      exit(1);
    }
    return;
  }

  if (args.imagePublish != null) {
    if (args.imageSourceType == null) {
      stderr.writeln('${red}Error: --source-type required (service or snapshot)$reset');
      exit(1);
    }
    final payload = <String, dynamic>{
      'source_type': args.imageSourceType,
      'source_id': args.imagePublish,
    };
    if (args.imageName != null) {
      payload['name'] = args.imageName;
    }
    if (args.imageDescription != null) {
      payload['description'] = args.imageDescription;
    }
    final result = await apiRequestCurl('/images', 'POST', jsonEncode(payload), publicKey, secretKey);
    print('${green}Image published$reset');
    print(jsonEncode(result));
    return;
  }

  if (args.imageVisibility != null) {
    if (args.imageVisibilityMode == null) {
      stderr.writeln('${red}Error: --visibility requires MODE (private, unlisted, or public)$reset');
      exit(1);
    }
    final payload = {'visibility': args.imageVisibilityMode};
    await apiRequestCurl('/images/${validatePathSegment(args.imageVisibility)}/visibility', 'POST', jsonEncode(payload), publicKey, secretKey);
    print('${green}Image visibility set to ${args.imageVisibilityMode}$reset');
    return;
  }

  if (args.imageSpawn != null) {
    final payload = <String, dynamic>{};
    if (args.imageName != null) {
      payload['name'] = args.imageName;
    }
    if (args.imagePorts != null) {
      payload['ports'] = parsePorts(args.imagePorts!);
    }
    final result = await apiRequestCurl('/images/${validatePathSegment(args.imageSpawn)}/spawn', 'POST', jsonEncode(payload), publicKey, secretKey);
    print('${green}Service spawned from image$reset');
    print(jsonEncode(result));
    return;
  }

  if (args.imageClone != null) {
    final payload = <String, dynamic>{};
    if (args.imageName != null) {
      payload['name'] = args.imageName;
    }
    if (args.imageDescription != null) {
      payload['description'] = args.imageDescription;
    }
    final result = await apiRequestCurl('/images/${validatePathSegment(args.imageClone)}/clone', 'POST', jsonEncode(payload), publicKey, secretKey);
    print('${green}Image cloned$reset');
    print(jsonEncode(result));
    return;
  }

  stderr.writeln('${red}Error: Use --list, --info ID, --delete ID, --lock ID, --unlock ID, --publish ID, --visibility ID MODE, --spawn ID, --clone ID, --owned, --shared, --public, --grant ID KEY, --revoke ID KEY, --trusted ID, or --transfer ID KEY$reset');
  exit(1);
}

// Image access management functions
Future<void> imageGrantAccess(String id, String trustedKey, String publicKey, String? secretKey) async {
  final payload = {'api_key': trustedKey};
  await apiRequestCurl('/images/${validatePathSegment(id)}/grant', 'POST', jsonEncode(payload), publicKey, secretKey);
  print('${green}Image $id access granted to $trustedKey$reset');
}

Future<void> imageRevokeAccess(String id, String trustedKey, String publicKey, String? secretKey) async {
  final payload = {'api_key': trustedKey};
  await apiRequestCurl('/images/${validatePathSegment(id)}/revoke', 'POST', jsonEncode(payload), publicKey, secretKey);
  print('${green}Image $id access revoked from $trustedKey$reset');
}

Future<void> imageListTrusted(String id, String publicKey, String? secretKey) async {
  final result = await apiRequestCurl('/images/${validatePathSegment(id)}/trusted', 'GET', null, publicKey, secretKey);
  final keys = (result['trusted_keys'] ?? result['trusted']) as List? ?? [];
  if (keys.isEmpty) {
    print('No trusted API keys.');
    return;
  }
  for (final k in keys) {
    if (k is Map) {
      print((k['api_key'] ?? k['trusted_api_key'] ?? '').toString());
    } else {
      print(k.toString());
    }
  }
}

Future<void> imageTransfer(String id, String toKey, String publicKey, String? secretKey) async {
  final endpoint = '/images/${validatePathSegment(id)}/transfer';
  final body = jsonEncode({'to_api_key': toKey});
  final (statusCode, responseBody) = await apiRequestCurlWithStatus(endpoint, 'POST', body, publicKey, secretKey);
  if (statusCode == 428) {
    if (await handleSudoChallenge(responseBody, endpoint, 'POST', body, publicKey, secretKey)) {
      print('${green}Image $id transferred to $toKey$reset');
    } else {
      stderr.writeln('${red}Error: Failed to transfer image (OTP verification failed)$reset');
      exit(1);
    }
  } else if (statusCode >= 200 && statusCode < 300) {
    print('${green}Image $id transferred to $toKey$reset');
  } else {
    stderr.writeln('${red}Error: Failed to transfer image (HTTP $statusCode)$reset');
    exit(1);
  }
}

// Snapshot functions
Future<void> cmdSnapshot(Args args) async {
  final keys = getApiKeys(args.apiKey, argsPublicKey: args.publicKey, account: args.account);
  final publicKey = keys[0]!;
  final secretKey = keys[1];

  if (args.snapshotList) {
    final result = await apiRequestCurl('/snapshots', 'GET', null, publicKey, secretKey);
    print(jsonEncode(result));
    return;
  }

  if (args.snapshotInfo != null) {
    final result = await apiRequestCurl('/snapshots/${validatePathSegment(args.snapshotInfo)}', 'GET', null, publicKey, secretKey);
    print(jsonEncode(result));
    return;
  }

  if (args.snapshotSession != null) {
    final sessionId = validatePathSegment(args.snapshotSession);
    final payload = <String, dynamic>{
      'hot': args.snapshotHot,
    };
    if (args.snapshotName != null) {
      payload['name'] = args.snapshotName;
    }
    final result = await apiRequestCurl('/sessions/$sessionId/snapshot', 'POST', jsonEncode(payload), publicKey, secretKey);
    print('${green}Snapshot created$reset');
    print(jsonEncode(result));
    return;
  }

  if (args.snapshotService != null) {
    final serviceId = validatePathSegment(args.snapshotService);
    final payload = <String, dynamic>{
      'hot': args.snapshotHot,
    };
    if (args.snapshotName != null) {
      payload['name'] = args.snapshotName;
    }
    final result = await apiRequestCurl('/services/$serviceId/snapshot', 'POST', jsonEncode(payload), publicKey, secretKey);
    print('${green}Snapshot created$reset');
    print(jsonEncode(result));
    return;
  }

  if (args.snapshotRestore != null) {
    await apiRequestCurl('/snapshots/${validatePathSegment(args.snapshotRestore)}/restore', 'POST', '{}', publicKey, secretKey);
    print('${green}Snapshot restored: ${args.snapshotRestore}$reset');
    return;
  }

  if (args.snapshotDelete != null) {
    final (statusCode, responseBody) = await apiRequestCurlWithStatus('/snapshots/${validatePathSegment(args.snapshotDelete)}', 'DELETE', null, publicKey, secretKey);
    if (statusCode == 428) {
      if (await handleSudoChallenge(responseBody, '/snapshots/${validatePathSegment(args.snapshotDelete)}', 'DELETE', null, publicKey, secretKey)) {
        print('${green}Snapshot deleted: ${args.snapshotDelete}$reset');
      } else {
        stderr.writeln('${red}Error: Failed to delete snapshot (OTP verification failed)$reset');
        exit(1);
      }
    } else if (statusCode >= 200 && statusCode < 300) {
      print('${green}Snapshot deleted: ${args.snapshotDelete}$reset');
    } else {
      stderr.writeln('${red}Error: Failed to delete snapshot (HTTP $statusCode)$reset');
      exit(1);
    }
    return;
  }

  if (args.snapshotLock != null) {
    await apiRequestCurl('/snapshots/${validatePathSegment(args.snapshotLock)}/lock', 'POST', '{}', publicKey, secretKey);
    print('${green}Snapshot locked: ${args.snapshotLock}$reset');
    return;
  }

  if (args.snapshotUnlock != null) {
    final (statusCode, responseBody) = await apiRequestCurlWithStatus('/snapshots/${validatePathSegment(args.snapshotUnlock)}/unlock', 'POST', '{}', publicKey, secretKey);
    if (statusCode == 428) {
      if (await handleSudoChallenge(responseBody, '/snapshots/${validatePathSegment(args.snapshotUnlock)}/unlock', 'POST', '{}', publicKey, secretKey)) {
        print('${green}Snapshot unlocked: ${args.snapshotUnlock}$reset');
      } else {
        stderr.writeln('${red}Error: Failed to unlock snapshot (OTP verification failed)$reset');
        exit(1);
      }
    } else if (statusCode >= 200 && statusCode < 300) {
      print('${green}Snapshot unlocked: ${args.snapshotUnlock}$reset');
    } else {
      stderr.writeln('${red}Error: Failed to unlock snapshot (HTTP $statusCode)$reset');
      exit(1);
    }
    return;
  }

  if (args.snapshotClone != null) {
    final payload = <String, dynamic>{
      'type': args.snapshotCloneType ?? 'session',
    };
    if (args.snapshotName != null) {
      payload['name'] = args.snapshotName;
    }
    if (args.snapshotPorts != null) {
      payload['ports'] = parsePorts(args.snapshotPorts!);
    }
    if (args.snapshotShell != null) {
      payload['shell'] = args.snapshotShell;
    }
    final result = await apiRequestCurl('/snapshots/${validatePathSegment(args.snapshotClone)}/clone', 'POST', jsonEncode(payload), publicKey, secretKey);
    print('${green}Snapshot cloned$reset');
    print(jsonEncode(result));
    return;
  }

  stderr.writeln('${red}Error: Use --list, --info ID, --session ID, --service ID, --restore ID, --delete ID, --lock ID, --unlock ID, or --clone ID$reset');
  exit(1);
}

// Session additional functions
Future<void> sessionInfo(String id, String publicKey, String? secretKey) async {
  final result = await apiRequestCurl('/sessions/${validatePathSegment(id)}', 'GET', null, publicKey, secretKey);
  print(jsonEncode(result));
}

Future<void> sessionBoost(String id, int vcpu, String publicKey, String? secretKey) async {
  final payload = {'vcpu': vcpu};
  await apiRequestCurl('/sessions/${validatePathSegment(id)}/boost', 'POST', jsonEncode(payload), publicKey, secretKey);
  print('${green}Session boosted to $vcpu vCPU$reset');
}

Future<void> sessionUnboost(String id, String publicKey, String? secretKey) async {
  await apiRequestCurl('/sessions/${validatePathSegment(id)}/unboost', 'POST', '{}', publicKey, secretKey);
  print('${green}Session unboosted to 1 vCPU$reset');
}

Future<void> sessionExecuteCmd(String id, String command, String publicKey, String? secretKey) async {
  final payload = {'language': 'bash', 'code': command};
  final result = await awaitServiceExecJob(
      await apiRequestCurl('/sessions/${validatePathSegment(id)}/execute', 'POST', jsonEncode(payload), publicKey, secretKey),
      publicKey, secretKey);
  final stdoutText = result['stdout'] as String?;
  final stderrText = result['stderr'] as String?;
  if (stdoutText != null && stdoutText.isNotEmpty) {
    stdout.write('$blue$stdoutText$reset');
  }
  if (stderrText != null && stderrText.isNotEmpty) {
    stderr.write('$red$stderrText$reset');
  }
  final exitCode = result['exit_code'];
  var rc = (exitCode is num) ? exitCode.toInt() : 0;
  final status = result['status']?.toString();
  if (rc == 0 && (status == 'failed' || status == 'timeout' || status == 'cancelled')) {
    stderr.writeln('${red}Error: job $status$reset');
    rc = 1;
  }
  if (rc != 0) {
    exit(rc > 0 && rc < 256 ? rc : 1);
  }
}

// Service additional functions
Future<void> serviceLock(String id, String publicKey, String? secretKey) async {
  await apiRequestCurl('/services/${validatePathSegment(id)}/lock', 'POST', '{}', publicKey, secretKey);
  print('${green}Service locked: $id$reset');
}

Future<void> serviceUnlock(String id, String publicKey, String? secretKey) async {
  final (statusCode, responseBody) = await apiRequestCurlWithStatus('/services/${validatePathSegment(id)}/unlock', 'POST', '{}', publicKey, secretKey);
  if (statusCode == 428) {
    if (await handleSudoChallenge(responseBody, '/services/${validatePathSegment(id)}/unlock', 'POST', '{}', publicKey, secretKey)) {
      print('${green}Service unlocked: $id$reset');
    } else {
      stderr.writeln('${red}Error: Failed to unlock service (OTP verification failed)$reset');
      exit(1);
    }
  } else if (statusCode >= 200 && statusCode < 300) {
    print('${green}Service unlocked: $id$reset');
  } else {
    stderr.writeln('${red}Error: Failed to unlock service (HTTP $statusCode)$reset');
    exit(1);
  }
}

Future<void> serviceRedeploy(String id, String? bootstrap, String publicKey, String? secretKey) async {
  final payload = bootstrap != null ? {'bootstrap': bootstrap} : <String, dynamic>{};
  await apiRequestCurl('/services/${validatePathSegment(id)}/redeploy', 'POST', jsonEncode(payload), publicKey, secretKey);
  print('${green}Service redeploying: $id$reset');
}

// PaaS logs: GET {portalBase}/logs/{source}[/stream], HMAC over the path only.
// Partner keys with log access; anything else answers 401/403. In-process HTTP.
int _unixNow() => DateTime.now().millisecondsSinceEpoch ~/ 1000;

String _logsQuery(String base, List<List<String?>> params) {
  final parts = <String>[];
  for (final p in params) {
    final v = p[1];
    if (v == null || v.isEmpty) continue;
    parts.add('${p[0]}=${Uri.encodeComponent(v)}');
  }
  return parts.isEmpty ? base : '$base?${parts.join('&')}';
}

/// Our log cursor path: a non-empty --cursor-file as-is (HOME never
/// consulted), else ~/.unsandbox/paas_log_cursor, or null when HOME is unset/empty.
String? _logCursorPath([String? cursorFile]) {
  if (cursorFile != null && cursorFile.isNotEmpty) return cursorFile;
  final home = Platform.environment['HOME'];
  if (home == null || home.isEmpty) return null;
  return '$home/.unsandbox/paas_log_cursor';
}

String? _readLogCursor([String? cursorFile]) {
  try {
    final path = _logCursorPath(cursorFile);
    if (path == null || FileSystemEntity.isLinkSync(path)) return null;
    final ts = int.parse(File(path).readAsStringSync().trim());
    if (ts <= 0) return null;
    final ago = _unixNow() - ts;
    return '${ago < 5 ? 5 : ago}s';
  } catch (_) {
    return null;
  }
}

/// Strict basename check for server-supplied artifact filenames (matches C's
/// is_safe_artifact_filename): rejects null/empty, '.', '..', a leading '-',
/// path separators ('/', '\\'), control characters (< 0x20, 0x7F) and names
/// longer than 255 bytes.
bool isSafeArtifactFilename(String? name) {
  if (name == null || name.isEmpty) return false;
  if (name == '.' || name == '..') return false;
  if (name.startsWith('-')) return false;
  final bytes = utf8.encode(name);
  if (bytes.length > 255) return false;
  for (final b in bytes) {
    if (b == 0x2f || b == 0x5c || b < 0x20 || b == 0x7f) return false;
  }
  return true;
}

/// Atomic private write: refuse symlinks (dangling ones too), create a random
/// temp in our target's directory exclusively (O_CREAT|O_EXCL) and chmod it
/// 0600 BEFORE any content is written, flush/close, chmod to [mode] (0600
/// default, 0700 for executables), then rename over our target. Our temp is
/// removed on any error. Throws on failure.
void writePrivateAtomic(String path, String content, {String mode = '600'}) {
  writePrivateAtomicBytes(path, utf8.encode(content), mode: mode);
}

/// Binary variant of [writePrivateAtomic]: our bytes are written as-is.
void writePrivateAtomicBytes(String path, List<int> bytes, {String mode = '600'}) {
  if (FileSystemEntity.isLinkSync(path)) {
    throw FileSystemException('Refusing to follow symlink', path);
  }
  final rnd = Random.secure();
  final suffix = List.generate(16, (_) => rnd.nextInt(256).toRadixString(16).padLeft(2, '0')).join();
  final target = File(path);
  final tmp = File('${target.absolute.parent.path}/.${target.uri.pathSegments.last}.$suffix.tmp');
  tmp.createSync(exclusive: true);
  try {
    if (!Platform.isWindows) {
      final r = Process.runSync('chmod', ['--', '600', tmp.path]);
      if (r.exitCode != 0) throw FileSystemException('chmod 600 failed', tmp.path);
    }
    final raf = tmp.openSync(mode: FileMode.writeOnly);
    try {
      raf.writeFromSync(bytes);
      raf.flushSync();
    } finally {
      raf.closeSync();
    }
    if (!Platform.isWindows && mode != '600') {
      final r = Process.runSync('chmod', ['--', mode, tmp.path]);
      if (r.exitCode != 0) throw FileSystemException('chmod $mode failed', tmp.path);
    }
    tmp.renameSync(path);
  } catch (_) {
    try {
      tmp.deleteSync();
    } catch (_) {}
    rethrow;
  }
}

/// Atomic 0600 symlink-refusing write. Only our default ~/.unsandbox is
/// created & tightened to 0700; a custom --cursor-file's parent is untouched.
void _writeLogCursor([String? cursorFile]) {
  try {
    final custom = cursorFile != null && cursorFile.isNotEmpty;
    final path = _logCursorPath(cursorFile);
    if (path == null) return;
    final dir = File(path).parent;
    if (!custom && !dir.existsSync()) {
      dir.createSync(recursive: true);
      Process.runSync('chmod', ['--', '700', dir.path]);
    }
    writePrivateAtomic(path, '${_unixNow()}\n');
  } catch (_) {}
}

Future<HttpClientResponse> _logsOpen(HttpClient client, String publicKey, String? secretKey, String path, String url, bool stream) async {
  final req = await client.getUrl(Uri.parse(url));
  // Never follow redirects: HMAC headers must not leak cross-origin
  req.followRedirects = false;
  req.headers.set('User-Agent', 'un-cli/2.0');
  req.headers.set('Authorization', 'Bearer $publicKey');
  if (stream) req.headers.set('Accept', 'text/event-stream');
  if (secretKey != null && secretKey.isNotEmpty) {
    // the secret only signs in-process; it never leaves this process
    final ts = _unixNow().toString();
    req.headers.set('X-Timestamp', ts);
    req.headers.set('X-Signature', hmacSha256Hex(utf8.encode(secretKey), utf8.encode('$ts:GET:$path:')));
  }
  return req.close();
}

void _logsPrintLine(String? source, String line) {
  if (source != null && source.isNotEmpty) {
    stdout.writeln('${source.padRight(12)} $line');
  } else {
    stdout.writeln(line);
  }
}

String _logsErrorText(String body) {
  try {
    final e = (jsonDecode(body) as Map)['error'];
    return e is String ? ' — $e' : '';
  } catch (_) {
    return '';
  }
}

/// Batch fetch from the portal; prints lines (or raw JSON). Returns an exit code.
Future<int> paasLogsFetch(String publicKey, String? secretKey, String source, int lines, String? since, String? grepPattern, String? level, bool jsonOutput, [String? cursorFile]) async {
  final path = '/logs/$source';
  final url = _logsQuery('$portalBase$path', [['lines', '$lines'], ['since', since], ['grep', grepPattern], ['level', level]]);
  final client = HttpClient()..connectionTimeout = const Duration(seconds: 30);
  try {
    int code;
    String body;
    String? retryAfter;
    try {
      final resp = await _logsOpen(client, publicKey, secretKey, path, url, false);
      code = resp.statusCode;
      retryAfter = resp.headers.value('retry-after');
      body = await resp.transform(utf8.decoder).join();
    } catch (e) {
      stderr.writeln('Error: Network error fetching logs: $e');
      return 1;
    }
    if (code != 200) {
      if (!printPaymentRateError(code, body, retryAfter)) {
        stderr.writeln('Error: HTTP $code${_logsErrorText(body)}');
      }
      return 1;
    }
    _writeLogCursor(cursorFile);
    if (jsonOutput) {
      stdout.writeln(body);
      return 0;
    }
    dynamic j;
    try { j = jsonDecode(body); } catch (_) {}
    final ls = j is Map ? j['lines'] : null;
    if (ls is! List) {
      stderr.writeln('Error: Invalid response format');
      return 1;
    }
    final isAll = (j as Map).containsKey('sources');
    for (final e in ls) {
      if (e is String) {
        _logsPrintLine(null, e);
      } else if (e is Map && e['line'] is String) {
        _logsPrintLine(isAll ? e['source'] as String? : null, e['line'] as String);
      }
    }
    return 0;
  } finally {
    client.close(force: true);
  }
}

/// Follow via SSE; reconnects with backoff (2 s doubling to 30 s), re-signing each time.
Future<int> paasLogsStream(String publicKey, String? secretKey, String source, String? grepPattern, String? level) async {
  final path = '/logs/$source/stream';
  stderr.writeln('Streaming $source logs... (Ctrl+C to stop)');
  var delay = 2;
  var lastRecv = 0;
  var reconnect = false;
  while (true) {
    String? since;
    if (reconnect && lastRecv > 0) {
      final gap = _unixNow() - lastRecv + 5;
      since = '${gap < 10 ? 10 : gap}s';
    }
    final url = _logsQuery('$portalBase$path', [['grep', grepPattern], ['level', level], ['since', since]]);
    final started = _unixNow();
    var code = 0;
    final client = HttpClient()..connectionTimeout = const Duration(seconds: 30);
    try {
      final resp = await _logsOpen(client, publicKey, secretKey, path, url, true);
      code = resp.statusCode;
      if (code == 200) {
        await for (final line in resp.transform(utf8.decoder).transform(const LineSplitter()).timeout(const Duration(seconds: 120))) {
          if (!line.startsWith('data: ')) continue;
          final payload = line.substring(6);
          if (payload == ':keepalive') continue;
          dynamic j;
          try { j = jsonDecode(payload); } catch (_) {}
          if (j is Map && j['line'] is String) {
            _logsPrintLine(j['source'] as String?, j['line'] as String);
            lastRecv = _unixNow();
          } else if (j is Map && j.containsKey('event')) {
            // lifecycle event (timeout/exit): nothing to print
          } else {
            _logsPrintLine(null, payload);
            lastRecv = _unixNow();
          }
        }
      } else {
        await resp.drain<void>();
      }
    } catch (_) {
      // dropped connection / timeout: reconnect below
    } finally {
      client.close(force: true);
    }
    if (code == 401 || code == 403) {
      stderr.writeln('Error: HTTP $code (auth failed)');
      return 1;
    } else if (code == 0 || code == 200 || code >= 500) {
      if (_unixNow() - started > 30) delay = 2;
      await Future.delayed(Duration(seconds: delay));
      delay = delay * 2 > 30 ? 30 : delay * 2;
      reconnect = true;
    } else {
      stderr.writeln('Error: HTTP $code');
      return 1;
    }
  }
}

const String _paasLogsHelp = '''Usage: un paas logs [options]

Fetch or stream PaaS production logs.

Sources:
  --all              All sources (default)
  --api              API server logs
  --portal           Portal server logs
  --pool NODE        Pool node logs (e.g., cammy, ai)
  --source SOURCE    Source string (api, portal, pool/cammy, all)

Options:
  --lines N, -n N    Number of lines (default: 100, max: 10000)
  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)
  --grep PATTERN     Filter log lines by pattern
  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit
  --follow, -f       Follow logs in real-time (Ctrl+C to stop)
  --json             Output raw JSON response
  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)
  -p KEY             Public key
  -k KEY             Secret key
  --account N        Account index in ~/.unsandbox/accounts.csv
  -h                 Show this help

Requires a partner API key with log access enabled.''';

int? _parseAccountIndex(String raw) {
  if (raw.isEmpty) return null;
  for (var i = 0; i < raw.length; i++) {
    final c = raw.codeUnitAt(i);
    if (c < 48 || c > 57) return null;
  }
  final parsed = int.tryParse(raw);
  return (parsed != null && parsed >= 0) ? parsed : null;
}

Future<int> cmdPaas(List<String> argv, {int? preAccount}) async {
  if (argv.isEmpty) {
    stderr.writeln('Usage: un paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs');
    return 1;
  }
  if (argv[0] != 'logs') {
    stderr.writeln("Error: Unknown paas command '${argv[0]}'");
    return 1;
  }
  var source = 'all';
  var lines = 100;
  String? since, grepPattern, level, pk, sk, cursorFile;
  int? account = preAccount;
  var follow = false, jsonOutput = false;
  for (var i = 1; i < argv.length; i++) {
    final opt = argv[i];
    final val = i + 1 < argv.length ? argv[i + 1] : null;
    if (opt == '-h' || opt == '--help') {
      stderr.writeln(_paasLogsHelp);
      return 0;
    } else if (opt == '--all') {
      source = 'all';
    } else if (opt == '--api') {
      source = 'api';
    } else if (opt == '--portal') {
      source = 'portal';
    } else if (opt == '--follow' || opt == '-f') {
      follow = true;
    } else if (opt == '--json') {
      jsonOutput = true;
    } else if (opt == '--account') {
      if (val == null) {
        stderr.writeln('${red}Error: --account requires a non-negative integer$reset');
        return 1;
      }
      final parsedAcct = _parseAccountIndex(val);
      if (parsedAcct == null) {
        stderr.writeln('${red}Error: --account must be a non-negative integer$reset');
        return 1;
      }
      account = parsedAcct;
      i++;
    } else if (opt.startsWith('--account=')) {
      final parsedAcct = _parseAccountIndex(opt.substring('--account='.length));
      if (parsedAcct == null) {
        stderr.writeln('${red}Error: --account must be a non-negative integer$reset');
        return 1;
      }
      account = parsedAcct;
    } else if (opt.startsWith('--cursor-file=')) {
      final v = opt.substring('--cursor-file='.length);
      cursorFile = v.isEmpty ? null : v;
    } else if (val == null) {
      continue;
    } else if (opt == '--pool') {
      source = 'pool/$val'; i++;
    } else if (opt == '--source') {
      source = val; i++;
    } else if (opt == '--lines' || opt == '-n') {
      final n = int.tryParse(val) ?? 1;
      lines = n < 1 ? 1 : (n > 10000 ? 10000 : n);
      i++;
    } else if (opt == '--since') {
      since = val; i++;
    } else if (opt == '--cursor-file') {
      cursorFile = val.isEmpty ? null : val; i++;
    } else if (opt == '--grep') {
      grepPattern = val; i++;
    } else if (opt == '--level' || opt == '-l') {
      level = val; i++;
    } else if (opt == '-p') {
      pk = val; i++;
    } else if (opt == '-k') {
      sk = val; i++;
    }
  }
  final keys = getApiKeys(sk, argsPublicKey: pk, account: account);
  final publicKey = keys[0]!;
  final secretKey = keys[1];
  if (follow) return paasLogsStream(publicKey, secretKey, source, grepPattern, level);
  return paasLogsFetch(publicKey, secretKey, source, lines, since ?? _readLogCursor(cursorFile) ?? '5m', grepPattern, level, jsonOutput, cursorFile);
}

// Library form kept for callers: prints the raw JSON response.
Future<void> logsFetch(String source, int lines, String? since, String? grepPattern, String publicKey, String? secretKey, {String? level}) async {
  await paasLogsFetch(publicKey, secretKey, source, lines, since ?? '5m', grepPattern, level, true);
}

// Utility functions
Future<bool> healthCheck() async {
  try {
    final result = await Process.run('curl', ['-s', '--max-time', curlMaxTime, '$apiBase/health']);
    print(result.stdout);
    return result.stdout.toString().contains('ok');
  } catch (e) {
    return false;
  }
}

String sdkVersion() {
  return '4.4.0';
}

/// The accounts.csv the credentials came from, or null (flags / environment
/// variables). Mirrors getApiKeys tiers.
String? credentialsCsvPath(Args args) {
  if (args.publicKey != null && args.publicKey!.isNotEmpty && args.apiKey != null && args.apiKey!.isNotEmpty) {
    return null;
  }
  var index = args.account;
  if (index == null) {
    final envPk = Platform.environment['UNSANDBOX_PUBLIC_KEY'] ?? '';
    final envSk = Platform.environment['UNSANDBOX_SECRET_KEY'] ?? '';
    if (envPk.isNotEmpty && envSk.isNotEmpty) return null;
    index = int.tryParse(Platform.environment['UNSANDBOX_ACCOUNT'] ?? '0') ?? 0;
  }
  final home = Platform.environment['HOME'] ?? '';
  final paths = [if (home.isNotEmpty) '$home/.unsandbox/accounts.csv', './accounts.csv'];
  for (final path in paths) {
    if (loadAccountsCSV(path, index) != null) return path;
  }
  return null;
}

/// Replace the secret on the line whose first field equals [publicKey]. Every other
/// line, field, comment and the order stay as they are. Refuses symlinks;
/// random O_EXCL 0600 temp + rename (writePrivateAtomic).
Future<bool> rewriteAccountsCsv(String path, String publicKey, String newSecret) async {
  if (FileSystemEntity.isLinkSync(path)) return false;
  final file = File(path);
  final lines = (await file.readAsString()).split('\n');
  final idx = lines.indexWhere((line) {
    final t = line.trim();
    final fields = line.split(',');
    return t.isNotEmpty && !t.startsWith('#') && fields.length >= 2 && fields[0].trim() == publicKey;
  });
  if (idx < 0) return false;
  final fields = lines[idx].split(',');
  fields[1] = newSecret;
  lines[idx] = fields.join(',');
  try {
    writePrivateAtomic(path, lines.join('\n'));
  } catch (_) {
    return false;
  }
  return true;
}

/// POST /keys/self/rotate-secret with body {}, HMAC computed in-process.
Future<List<dynamic>> rotatePost(String publicKey, String secretKey, String? otp, String? challenge) async {
  const path = '/keys/self/rotate-secret';
  const body = '{}';
  final timestamp = (DateTime.now().millisecondsSinceEpoch ~/ 1000).toString();
  final signature = hmacSha256Hex(utf8.encode(secretKey), utf8.encode('$timestamp:POST:$path:$body'));
  final client = HttpClient();
  try {
    final req = await client.postUrl(Uri.parse('$apiBase$path'));
    // Never follow redirects: HMAC headers must not leak cross-origin
    req.followRedirects = false;
    req.headers.set('Authorization', 'Bearer $publicKey');
    req.headers.set('X-Timestamp', timestamp);
    req.headers.set('X-Signature', signature);
    req.headers.contentType = ContentType('application', 'json');
    if (otp != null) {
      req.headers.set('X-Sudo-OTP', otp);
    }
    if (challenge != null && challenge.isNotEmpty) {
      req.headers.set('X-Sudo-Challenge', challenge);
    }
    final bodyBytes = utf8.encode(body);
    req.contentLength = bodyBytes.length;
    req.add(bodyBytes);
    final resp = await req.close();
    final text = await resp.transform(utf8.decoder).join();
    Map<String, dynamic> data = {};
    try {
      final decoded = jsonDecode(text);
      if (decoded is Map<String, dynamic>) data = decoded;
    } catch (_) {}
    // [status, parsed body, raw body, Retry-After header]
    return [resp.statusCode, data, text, resp.headers.value('retry-after')];
  } finally {
    client.close();
  }
}

/// stdin.hasTerminal reports any character device (such as /dev/null) as a
/// terminal; reading the echo mode needs a real tty and throws otherwise.
bool stdinIsTerminal() {
  try {
    stdin.echoMode;
    return stdin.hasTerminal;
  } catch (_) {
    return false;
  }
}

/// un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
Future<void> cmdKeyRotate(Args args) async {
  final keys = getApiKeys(args.apiKey, argsPublicKey: args.publicKey, account: args.account);
  final publicKey = keys[0]!;
  final secretKey = keys[1];
  if (secretKey == null || secretKey.isEmpty) {
    stderr.writeln('Error: authentication failed');
    exit(3);
  }
  // No HOME: no private challenge file (never fall back to the cwd)
  final home = Platform.environment['HOME'];
  final Directory? dir = (home == null || home.isEmpty) ? null : Directory('$home/.unsandbox');
  final hash = _hex(sha256Bytes(utf8.encode(publicKey))).substring(0, 16);
  final File? challengeFile = dir == null ? null : File('${dir.path}/rotate-$hash.challenge');

  List<dynamic> result;
  if (args.keyOtp != null) {
    if (challengeFile == null) {
      stderr.writeln('Error: HOME is not set; cannot locate rotation challenge');
      exit(2);
    }
    if (FileSystemEntity.isLinkSync(challengeFile.path)) {
      stderr.writeln('Error: refusing to follow symlink ${challengeFile.path}');
      exit(2);
    }
    if (!challengeFile.existsSync()) {
      stderr.writeln('Error: no rotation in progress; run: un key --rotate');
      exit(2);
    }
    final challenge = (await challengeFile.readAsString()).trim();
    result = await rotatePost(publicKey, secretKey, args.keyOtp!.trim(), challenge);
    // Keep our challenge on 400/401/403/429/5xx so a mistyped code or a rate
    // limit can be retried; it is spent on success and gone on 404/410.
    final otpStatus = result[0] as int;
    if ((otpStatus >= 200 && otpStatus < 300) || otpStatus == 404 || otpStatus == 410) {
      if (challengeFile.existsSync()) await challengeFile.delete();
    }
  } else {
    result = await rotatePost(publicKey, secretKey, null, null);
    if (result[0] == 428) {
      final challenge = ((result[1] as Map<String, dynamic>)['challenge_id'] ?? '').toString();
      if (stdinIsTerminal()) {
        stderr.writeln('One-time code emailed to the key owner.');
        stderr.write('Code: ');
        await stderr.flush();
        final otp = (stdin.readLineSync() ?? '').trim();
        if (otp.isEmpty) {
          stderr.writeln('Error: cancelled');
          exit(1);
        }
        result = await rotatePost(publicKey, secretKey, otp, challenge);
      } else {
        if (dir == null || challengeFile == null) {
          stderr.writeln('${red}Error: HOME is not set; cannot save rotation challenge (use a terminal to enter the code)$reset');
          exit(1);
        }
        await dir.create(recursive: true);
        await Process.run('chmod', ['700', dir.path]);
        try {
          writePrivateAtomic(challengeFile.path, challenge);
        } catch (e) {
          stderr.writeln('${red}Error: cannot write ${challengeFile.path}: $e$reset');
          exit(1);
        }
        print('One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE');
        await stdout.flush();
        exit(0);
      }
    }
  }

  final code = result[0] as int;
  final data = result[1] as Map<String, dynamic>;
  if (code != 200) {
    if (code == 403 && data['error'] == 'email_required') {
      stderr.writeln('Error: this key has no email; add one or use POST /keys/recover');
      exit(3);
    }
    if (code == 401) {
      stderr.writeln('Error: authentication failed');
      exit(3);
    }
    if (printPaymentRateError(code, result[2] as String, result[3] as String?)) {
      exit(4);
    }
    stderr.writeln('Error: ${data['message'] ?? data['error'] ?? 'HTTP $code'}');
    exit(4);
  }
  final newSecret = (data['secret'] ?? '').toString();
  if (newSecret.isEmpty) {
    stderr.writeln('Error: API returned no secret');
    exit(4);
  }

  final csvPath = credentialsCsvPath(args);
  if (csvPath != null && await rewriteAccountsCsv(csvPath, publicKey, newSecret)) {
    print('Secret rotated. Updated $csvPath (public key $publicKey).');
  } else {
    print('New secret (shown once, store it now): $newSecret');
    print('Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.');
  }
}

Future<void> cmdKey(Args args) async {
  if (args.keyRotate) {
    await cmdKeyRotate(args);
    return;
  }
  final keys = getApiKeys(args.apiKey, argsPublicKey: args.publicKey, account: args.account);
  final publicKey = keys[0]!;
  final secretKey = keys[1];

  // Handle --buy-credit: open our portal's buy credit page
  if (args.keyBuyCredit) {
    final url = '$portalBase/buy-credit?key=${Uri.encodeComponent(publicKey)}';
    print('Opening buy credit page in browser...');
    print("If browser doesn't open, visit: $url");
    // Only plain http(s) URLs with a non-empty host and no whitespace /
    // control characters reach an opener, and never through a shell
    // (Windows: rundll32, not cmd /c start; runInShell stays false).
    if (!RegExp(r'^https?://[^/?#]+', caseSensitive: false).hasMatch(url) ||
        RegExp(r'[\s\x00-\x1f\x7f]').hasMatch(url)) {
      stderr.writeln('${red}Error: refusing to open unexpected URL$reset');
      exit(1);
    }
    try {
      if (Platform.isMacOS) {
        await Process.run('open', [url]);
      } else if (Platform.isLinux) {
        await Process.run('xdg-open', [url]);
      } else if (Platform.isWindows) {
        await Process.run('rundll32', ['url.dll,FileProtocolHandler', url]);
      }
    } catch (_) {}
    return;
  }

  int code;
  String text;
  try {
    (code, text) = await apiRequestCurlWithStatus('/keys/validate', 'POST', null, publicKey, secretKey);
  } catch (e) {
    stderr.writeln('${red}Error: request to $apiBase/keys/validate failed: $e$reset');
    exit(1);
  }
  if (code == 0) {
    stderr.writeln('${red}Error: request to $apiBase/keys/validate failed$reset');
    exit(1);
  }
  Map<String, dynamic> result = {};
  try {
    final d = jsonDecode(text);
    if (d is Map<String, dynamic>) result = d;
  } catch (_) {}

  String state;
  String reason;
  if (code == 200) {
    state = result['status']?.toString() ?? (result['valid'] == true ? 'active' : 'invalid');
    reason = 'status $state';
  } else if (code == 401) {
    reason = result['error']?.toString() ?? 'unauthorized';
    state = (reason == ':expired' || reason == 'expired')
        ? 'expired'
        : (reason == ':suspended' || reason == 'suspended') ? 'suspended' : 'invalid';
  } else {
    final msg = result['error'] ?? result['message'];
    stderr.writeln('${red}Error: HTTP $code${msg != null ? ' $msg' : ''}$reset');
    exit(4);
  }

  if (state == 'expired') {
    print('${red}Expired$reset');
    print('Public Key: $publicKey');
    print('${yellow}To buy credit: Visit $portalBase/buy-credit?key=$publicKey$reset');
    exit(3);
  } else if (state == 'suspended') {
    print('${red}Suspended$reset');
    print('Public Key: $publicKey');
    exit(3);
  } else if (state != 'active') {
    print('${red}Invalid$reset');
    print('Public Key: $publicKey');
    print('Reason: $reason');
    exit(3);
  }

  var expires = 'N/A';
  var remaining = 'N/A';
  final vt = result['valid_through'];
  if (vt is num) {
    final secs = vt.toInt() ~/ 1000;
    final dt = DateTime.fromMillisecondsSinceEpoch(secs * 1000, isUtc: true);
    String two(int n) => n.toString().padLeft(2, '0');
    expires = '${dt.year.toString().padLeft(4, '0')}-${two(dt.month)}-${two(dt.day)}T${two(dt.hour)}:${two(dt.minute)}:${two(dt.second)}Z';
    final left = secs - DateTime.now().millisecondsSinceEpoch ~/ 1000;
    remaining = left <= 0
        ? 'expired'
        : '${left ~/ 86400}d ${(left % 86400) ~/ 3600}h ${(left % 3600) ~/ 60}m';
  }
  print('${green}Valid$reset');
  print('Public Key: $publicKey');
  // Billing (ticket #155): "billing" wins, else derive from deprecated "tier"
  final b = result['billing'];
  final t = result['tier'];
  final billing = (b is String && b.isNotEmpty)
      ? b
      : (t is num) ? (t == -1 ? 'free' : t == 0 ? 'demo' : 'credit') : 'N/A';
  final conc = result['concurrency'];
  final credit = result['credit_balance_usd'];
  print('Billing: $billing');
  print('Concurrency: ${conc is num ? conc.toInt() : 'N/A'}');
  if (billing == 'credit' && credit is String) {
    print('Credit: \$$credit');
  }
  print('Status: ${result['status'] ?? 'N/A'}');
  print('Expires: $expires');
  print('Time Remaining: $remaining');
}

// Normalize a --os value: linux or freebsd (case-insensitive), else error and exit
String normalizeTargetOs(String value) {
  final os = value.toLowerCase();
  if (os != 'linux' && os != 'freebsd') {
    stderr.writeln("${red}Error: invalid --os '$value' (expected linux or freebsd)$reset");
    exit(1);
  }
  return os;
}

Future<List<Map<String, String>>> buildInputFiles(List<String> files, List<String> filePaths) async {
  final inputFiles = <Map<String, String>>[];
  for (final filepath in files) {
    final file = File(filepath);
    if (!await file.exists()) {
      stderr.writeln('${red}Error: Input file not found: $filepath$reset');
      exit(1);
    }
    final content = await file.readAsBytes();
    inputFiles.add({
      'filename': filepath.split(RegExp(r'[/\\]')).last,
      'content': base64Encode(content),
    });
  }
  for (final filepath in filePaths) {
    final file = File(filepath);
    if (!await file.exists()) {
      stderr.writeln('${red}Error: Input file not found: $filepath$reset');
      exit(1);
    }
    final content = await file.readAsBytes();
    inputFiles.add({
      'filename': filepath,
      'content': base64Encode(content),
    });
  }
  return inputFiles;
}

Args parseArgs(List<String> argv) {
  final args = Args();
  var i = 0;
  String requireArg(String flag) {
    if (i + 1 >= argv.length) {
      stderr.writeln('${red}Error: $flag requires a value$reset');
      exit(1);
    }
    return argv[++i];
  }

  while (i < argv.length) {
    final flag = argv[i];
    switch (flag) {
      case 'session':
        args.command = 'session';
        break;
      case 'service':
        args.command = 'service';
        break;
      case 'image':
        args.command = 'image';
        break;
      case 'snapshot':
        args.command = 'snapshot';
        break;
      case 'key':
        args.command = 'key';
        break;
      case 'languages':
        args.command = 'languages';
        break;
      case '--json':
        args.serviceJson = true;
        if (args.command == 'languages') {
          args.languagesJson = true;
        }
        break;
      case '-k':
      case '--api-key':
        args.apiKey = requireArg(flag);
        break;
      case '-p':
      case '--public-key':
        args.publicKey = requireArg(flag);
        break;
      case '--account':
        final rawAcct = requireArg(flag);
        final parsedAcct = _parseAccountIndex(rawAcct);
        if (parsedAcct == null) {
          stderr.writeln('${red}Error: --account must be a non-negative integer$reset');
          exit(1);
        }
        args.account = parsedAcct;
        break;
      case '-n':
      case '--network':
        args.network = requireArg(flag);
        break;
      case '-v':
      case '--vcpu':
        if (i + 1 >= argv.length) {
          stderr.writeln('${red}Error: $flag requires a vCPU count (1-8)$reset');
          exit(1);
        }
        final parsedVcpu = int.tryParse(argv[++i]);
        if (parsedVcpu == null || parsedVcpu < 1 || parsedVcpu > 8) {
          stderr.writeln('${red}Error: vCPU must be an integer between 1 and 8$reset');
          exit(1);
        }
        args.vcpu = parsedVcpu;
        args.vcpuSpecified = true;
        args.serviceResizeVcpu = parsedVcpu;
        break;
      case '-e':
      case '--env':
        args.env.add(requireArg(flag));
        break;
      case '-f':
      case '--file':
      case '--files':
        args.files.add(requireArg(flag));
        break;
      case '-F':
      case '--file-path':
        args.filePaths.add(requireArg(flag));
        break;
      case '-a':
      case '--artifacts':
        args.artifacts = true;
        break;
      case '-o':
      case '--output':
      case '--output-dir':
        if (i + 1 >= argv.length) {
          stderr.writeln('Error: $flag requires a directory argument');
          exit(2);
        }
        args.outputDir = argv[++i];
        // -o DIR implies -a: ask the API to return artifacts
        args.artifacts = true;
        break;
      case '-l':
      case '--list':
        if (args.command == 'session') {
          args.sessionList = true;
        } else if (args.command == 'service') {
          args.serviceList = true;
        } else if (args.command == 'image') {
          args.imageList = true;
        } else if (args.command == 'snapshot') {
          args.snapshotList = true;
        }
        break;
      case '-s':
      case '--shell':
        final shellVal = requireArg(flag);
        if (args.command == 'snapshot') {
          args.snapshotShell = shellVal;
        } else {
          args.sessionShell = shellVal;
        }
        break;
      case '--kill':
        args.sessionKill = requireArg(flag);
        break;
      case '--boost':
        if (i + 1 >= argv.length) {
          stderr.writeln('${red}Error: --boost requires a session ID$reset');
          exit(1);
        }
        args.sessionBoost = argv[++i];
        break;
      case '--unboost':
        if (i + 1 >= argv.length) {
          stderr.writeln('${red}Error: --unboost requires a session ID$reset');
          exit(1);
        }
        args.sessionUnboost = argv[++i];
        break;
      case '--tmux':
        args.sessionTmux = true;
        break;
      case '--screen':
        args.sessionScreen = true;
        break;
      case '--name':
        final nameVal = requireArg(flag);
        if (args.command == 'image') {
          args.imageName = nameVal;
        } else if (args.command == 'snapshot') {
          args.snapshotName = nameVal;
        } else {
          args.serviceName = nameVal;
        }
        break;
      case '--ports':
        final portsVal = requireArg(flag);
        if (args.command == 'image') {
          args.imagePorts = portsVal;
        } else if (args.command == 'snapshot') {
          args.snapshotPorts = portsVal;
        } else {
          args.servicePorts = portsVal;
        }
        break;
      case '--domains':
        args.serviceDomains = requireArg(flag);
        break;
      case '--type':
        final typeVal = requireArg(flag);
        if (args.command == 'snapshot') {
          args.snapshotCloneType = typeVal;
        } else {
          args.serviceType = typeVal;
        }
        break;
      case '--bootstrap':
        args.serviceBootstrap = requireArg(flag);
        break;
      case '--bootstrap-file':
        args.serviceBootstrapFile = requireArg(flag);
        break;
      // --info handled below in the image command section
      case '--logs':
        args.serviceLogs = requireArg(flag);
        break;
      case '--tail':
        args.serviceTail = requireArg(flag);
        break;
      case '--freeze':
        args.serviceSleep = requireArg(flag);
        break;
      case '--unfreeze':
        args.serviceWake = requireArg(flag);
        break;
      case '--destroy':
        args.serviceDestroy = requireArg(flag);
        break;
      case '--redeploy':
        args.serviceRedeploy = requireArg(flag);
        break;
      case '--resize':
        args.serviceResize = requireArg(flag);
        break;
      case '--add-domain':
        args.serviceAddDomain = requireArg(flag);
        break;
      case '--remove-domain':
        args.serviceRemoveDomain = requireArg(flag);
        break;
      case '--set-domains':
        args.serviceSetDomains = requireArg(flag);
        break;
      case '--execute':
        args.serviceExecute = requireArg(flag);
        break;
      case '--command':
        args.serviceCommand = requireArg(flag);
        break;
      case '--dump-bootstrap':
        args.serviceDumpBootstrap = requireArg(flag);
        break;
      case '--dump-file':
        args.serviceDumpFile = requireArg(flag);
        break;
      case '--unfreeze-on-demand':
      case '--with-unfreeze-on-demand':
        args.serviceCreateUnfreezeOnDemand = true;
        break;
      case '--set-unfreeze-on-demand':
        if (i + 2 >= argv.length) {
          stderr.writeln('${red}Error: --set-unfreeze-on-demand requires ID and true|false$reset');
          exit(1);
        }
        args.serviceUnfreezeOnDemand = argv[++i];
        final rawUodBool = argv[++i];
        final lowerUodBool = rawUodBool.toLowerCase();
        if (lowerUodBool == 'true' || lowerUodBool == '1') {
          args.serviceUnfreezeOnDemandEnabled = true;
        } else if (lowerUodBool == 'false' || lowerUodBool == '0') {
          args.serviceUnfreezeOnDemandEnabled = false;
        } else {
          stderr.writeln('${red}Error: --set-unfreeze-on-demand requires true|false (or 1|0), got: $rawUodBool$reset');
          exit(1);
        }
        break;
      case '--auto-unfreeze':
        if (i + 1 >= argv.length || argv[i + 1].isEmpty || argv[i + 1].startsWith('-')) {
          stderr.writeln('${red}Error: --auto-unfreeze requires a service ID$reset');
          exit(1);
        }
        args.serviceUnfreezeOnDemand = argv[++i];
        args.serviceUnfreezeOnDemandEnabled = true;
        break;
      case '--no-auto-unfreeze':
        if (i + 1 >= argv.length || argv[i + 1].isEmpty || argv[i + 1].startsWith('-')) {
          stderr.writeln('${red}Error: --no-auto-unfreeze requires a service ID$reset');
          exit(1);
        }
        args.serviceUnfreezeOnDemand = argv[++i];
        args.serviceUnfreezeOnDemandEnabled = false;
        break;
      case '--show-freeze-page':
        if (i + 1 >= argv.length || argv[i + 1].isEmpty || argv[i + 1].startsWith('-')) {
          stderr.writeln('${red}Error: --show-freeze-page requires a service ID$reset');
          exit(1);
        }
        args.serviceShowFreezePage = argv[++i];
        args.serviceShowFreezePageEnabled = true;
        break;
      case '--no-show-freeze-page':
        if (i + 1 >= argv.length || argv[i + 1].isEmpty || argv[i + 1].startsWith('-')) {
          stderr.writeln('${red}Error: --no-show-freeze-page requires a service ID$reset');
          exit(1);
        }
        args.serviceShowFreezePage = argv[++i];
        args.serviceShowFreezePageEnabled = false;
        break;
      case '--buy-credit':
        args.keyBuyCredit = true;
        break;
      case '--rotate':
        args.keyRotate = true;
        break;
      case '--otp':
        args.keyOtp = requireArg(flag);
        break;
      case '--env-file':
        args.envFile = requireArg(flag);
        break;
      case '--info':
        final infoVal = requireArg(flag);
        if (args.command == 'service') {
          args.serviceInfo = infoVal;
        } else if (args.command == 'image') {
          args.imageInfo = infoVal;
        } else if (args.command == 'snapshot') {
          args.snapshotInfo = infoVal;
        }
        break;
      case '--delete':
        final deleteVal = requireArg(flag);
        if (args.command == 'image') {
          args.imageDelete = deleteVal;
        } else if (args.command == 'snapshot') {
          args.snapshotDelete = deleteVal;
        }
        break;
      case '--lock':
        if (i + 1 >= argv.length) {
          stderr.writeln('${red}Error: --lock requires an ID$reset');
          exit(1);
        }
        final lockId = argv[++i];
        if (args.command == 'service') {
          args.serviceLock = lockId;
        } else if (args.command == 'image') {
          args.imageLock = lockId;
        } else if (args.command == 'snapshot') {
          args.snapshotLock = lockId;
        }
        break;
      case '--unlock':
        if (i + 1 >= argv.length) {
          stderr.writeln('${red}Error: --unlock requires an ID$reset');
          exit(1);
        }
        final unlockId = argv[++i];
        if (args.command == 'service') {
          args.serviceUnlock = unlockId;
        } else if (args.command == 'image') {
          args.imageUnlock = unlockId;
        } else if (args.command == 'snapshot') {
          args.snapshotUnlock = unlockId;
        }
        break;
      case '--publish':
        if (args.command == 'image') {
          args.imagePublish = requireArg(flag);
        }
        break;
      case '--source-type':
        args.imageSourceType = requireArg(flag);
        break;
      case '--owned':
        args.imageFilter = 'owned';
        break;
      case '--shared':
        args.imageFilter = 'shared';
        break;
      case '--public':
        args.imageFilter = 'public';
        break;
      case '--grant':
        if (i + 2 >= argv.length) {
          stderr.writeln('${red}Error: --grant requires ID and KEY$reset');
          exit(1);
        }
        args.imageGrant = argv[++i];
        args.imageGrantKey = argv[++i];
        break;
      case '--revoke':
        if (i + 2 >= argv.length) {
          stderr.writeln('${red}Error: --revoke requires ID and KEY$reset');
          exit(1);
        }
        args.imageRevoke = argv[++i];
        args.imageRevokeKey = argv[++i];
        break;
      case '--trusted':
        args.imageTrusted = requireArg(flag);
        break;
      case '--transfer':
        if (i + 2 >= argv.length) {
          stderr.writeln('${red}Error: --transfer requires ID and KEY$reset');
          exit(1);
        }
        args.imageTransfer = argv[++i];
        args.imageTransferKey = argv[++i];
        break;
      case '--description':
        args.imageDescription = requireArg(flag);
        break;
      case '--visibility':
        if (args.command == 'image') {
          args.imageVisibility = requireArg(flag);
          if (i + 1 < argv.length && !argv[i + 1].startsWith('-')) {
            args.imageVisibilityMode = argv[++i];
          }
        }
        break;
      case '--spawn':
        if (args.command == 'image') {
          args.imageSpawn = requireArg(flag);
        }
        break;
      case '--clone':
        final cloneVal = requireArg(flag);
        if (args.command == 'image') {
          args.imageClone = cloneVal;
        } else if (args.command == 'snapshot') {
          args.snapshotClone = cloneVal;
        }
        break;
      case '--session':
        if (args.command == 'snapshot') {
          args.snapshotSession = requireArg(flag);
        }
        break;
      case '--service':
        if (args.command == 'snapshot') {
          args.snapshotService = requireArg(flag);
        }
        break;
      case '--restore':
        if (args.command == 'snapshot') {
          args.snapshotRestore = requireArg(flag);
        }
        break;
      case '--clone-type':
        if (args.command == 'snapshot') {
          args.snapshotCloneType = requireArg(flag);
        }
        break;
      case '--snapshot':
        if (i + 1 >= argv.length) {
          stderr.writeln('${red}Error: --snapshot requires an ID$reset');
          exit(1);
        }
        args.snapshot = argv[++i];
        break;
      case '--snapshot-name':
        if (i + 1 >= argv.length) {
          stderr.writeln('${red}Error: --snapshot-name requires a name$reset');
          exit(1);
        }
        args.snapshotName = argv[++i];
        break;
      case '--hot':
        args.snapshotHot = true;
        break;
      case '--fork':
        if (i + 1 >= argv.length || argv[i + 1].isEmpty || argv[i + 1].startsWith('-')) {
          stderr.writeln('${red}Error: --fork requires a service ID$reset');
          exit(2);
        }
        args.serviceFork = argv[++i];
        break;
      case '--no-start':
        args.serviceNoStart = true;
        break;
      case '--cron':
        if (i + 1 >= argv.length || argv[i + 1].isEmpty || argv[i + 1].startsWith('-')) {
          stderr.writeln('${red}Error: --cron requires a service ID$reset');
          exit(2);
        }
        args.serviceCron = argv[++i];
        break;
      case '--cron-set':
        if (i + 3 >= argv.length || argv[i + 1].isEmpty || argv[i + 1].startsWith('-')) {
          stderr.writeln('${red}Error: --cron-set requires ID, SCHEDULE, and COMMAND$reset');
          exit(2);
        }
        args.serviceCronSet = argv[i + 1];
        args.serviceCronSchedule = argv[i + 2];
        args.serviceCronCommand = argv[i + 3];
        i += 3;
        break;
      case '--cron-sync':
        if (i + 1 >= argv.length || argv[i + 1].isEmpty || argv[i + 1].startsWith('-')) {
          stderr.writeln('${red}Error: --cron-sync requires a service ID$reset');
          exit(2);
        }
        args.serviceCronSync = argv[++i];
        break;
      case '--cron-clear':
        if (i + 1 >= argv.length || argv[i + 1].isEmpty || argv[i + 1].startsWith('-')) {
          stderr.writeln('${red}Error: --cron-clear requires a service ID$reset');
          exit(2);
        }
        args.serviceCronClear = argv[++i];
        break;
      case '--max-unattended':
        if (i + 1 >= argv.length || argv[i + 1].isEmpty) {
          stderr.writeln('${red}Error: --max-unattended requires an integer between 1 and 100$reset');
          exit(2);
        }
        args.serviceMaxUnattended = argv[++i];
        break;
      case 'env':
        if (args.command == 'service' && i + 1 < argv.length) {
          args.envAction = argv[++i];
          if (i + 1 < argv.length && !argv[i + 1].startsWith('-')) {
            args.envTarget = argv[++i];
          }
        }
        break;
      case '--os':
        if (i + 1 >= argv.length) {
          stderr.writeln('${red}Error: --os requires a value: linux or freebsd$reset');
          exit(1);
        }
        args.targetOs = normalizeTargetOs(argv[++i]);
        break;
      default:
        if (flag.startsWith('--os=')) {
          args.targetOs = normalizeTargetOs(flag.substring(5));
        } else if (flag.startsWith('--fork=')) {
          final v = flag.substring('--fork='.length);
          if (v.isEmpty) {
            stderr.writeln('${red}Error: --fork requires a service ID$reset');
            exit(2);
          }
          args.serviceFork = v;
        } else if (flag.startsWith('--cron=')) {
          final v = flag.substring('--cron='.length);
          if (v.isEmpty) {
            stderr.writeln('${red}Error: --cron requires a service ID$reset');
            exit(2);
          }
          args.serviceCron = v;
        } else if (flag.startsWith('--cron-sync=')) {
          final v = flag.substring('--cron-sync='.length);
          if (v.isEmpty) {
            stderr.writeln('${red}Error: --cron-sync requires a service ID$reset');
            exit(2);
          }
          args.serviceCronSync = v;
        } else if (flag.startsWith('--cron-clear=')) {
          final v = flag.substring('--cron-clear='.length);
          if (v.isEmpty) {
            stderr.writeln('${red}Error: --cron-clear requires a service ID$reset');
            exit(2);
          }
          args.serviceCronClear = v;
        } else if (flag.startsWith('--max-unattended=')) {
          final v = flag.substring('--max-unattended='.length);
          if (v.isEmpty) {
            stderr.writeln('${red}Error: --max-unattended requires an integer between 1 and 100$reset');
            exit(2);
          }
          args.serviceMaxUnattended = v;
        } else if (flag.startsWith('--account=')) {
          final parsedAcct = _parseAccountIndex(flag.substring('--account='.length));
          if (parsedAcct == null) {
            stderr.writeln('${red}Error: --account must be a non-negative integer$reset');
            exit(1);
          }
          args.account = parsedAcct;
        } else if (flag.startsWith('-')) {
          stderr.writeln('${red}Unknown option: $flag$reset');
          exit(1);
        } else {
          args.sourceFile = flag;
        }
    }
    i++;
  }
  return args;
}

void printHelp() {
  print('''
Usage: dart un.dart [options] <source_file>
       dart un.dart session [options]
       dart un.dart service [options]
       dart un.dart snapshot [options]
       dart un.dart image [options]
       dart un.dart key [options]
       dart un.dart languages [--json]

Execute options:
  -e KEY=VALUE      Set environment variable
  -f, --file FILE   Add input file
  -F, --file-path FILE  Add input file with path preserved
  -a                Return artifacts
  -o DIR            Output directory for artifacts
  -n MODE           Network mode (zerotrust/semitrusted)
  --os OS           Target OS: linux (default) or freebsd (execute, session, service)
  -v N              vCPU count (1-8)
  -p KEY            Public key (use with -k for secret key)
  -k KEY            Secret/API key
  --account N       Use row N from accounts.csv (0-based)

Session options:
  --list            List active sessions
  --shell NAME      Shell/REPL to use
  --tmux            Enable persistence with tmux
  --screen          Enable persistence with screen
  --kill ID         Terminate session
  --boost ID        Boost session vCPU (optional -v/--vcpu N, default 2, range 1-8)
  --unboost ID      Unboost session back to 1 vCPU

Service options:
  --list            List services
  --name NAME       Service name
  --ports PORTS     Comma-separated ports
  --domains DOMAINS Comma-separated custom domains
  --type TYPE       Service type (minecraft/mumble/teamspeak/source/tcp/udp)
  --bootstrap CMD   Bootstrap command
  -e KEY=VALUE      Environment variable for vault
  --env-file FILE   Load vault variables from file
  --info ID         Get service details
  --logs ID         Get all logs
  --tail ID         Get full log history
  --freeze ID       Freeze service
  --unfreeze ID     Unfreeze service
  --set-unfreeze-on-demand ID true|false  Set unfreeze-on-demand for service
  --auto-unfreeze ID        Enable auto-unfreeze on HTTP request
  --no-auto-unfreeze ID     Disable auto-unfreeze
  --show-freeze-page ID     Show freeze page when frozen (default)
  --no-show-freeze-page ID  Return JSON error when frozen
  --unfreeze-on-demand      Enable unfreeze-on-demand when creating service (alias: --with-unfreeze-on-demand)
  --destroy ID      Destroy service
  --resize ID       Resize service (requires -v/--vcpu N)
  --add-domain ID   Add custom domains (requires --domains)
  --remove-domain ID  Remove custom domains (requires --domains)
  --set-domains ID  Replace all custom domains (requires --domains)
  --redeploy ID     Redeploy service
  --execute ID      Execute command in service
  --command CMD     Command to execute (with --execute)
  --dump-bootstrap ID   Dump bootstrap script
  --dump-file FILE      File to save bootstrap (with --dump-bootstrap)
  --fork ID             Fork service into a new service (with --name, --ports, -v, -n, --no-start, --json)
  --no-start            Create forked service without starting it (with --fork)
  --cron ID             Get service cron configuration and recent runs
  --cron-set ID SCHEDULE COMMAND  Set service cron entry
  --cron-sync ID        Sync cron entries from /etc/crontabs/root
  --cron-clear ID       Clear all cron entries for service
  --max-unattended N    Max unattended cron runs 1-100 (with --cron-set/--cron-sync)
  --json                Output raw JSON response (with --fork/--cron*)

Service env commands:
  env status ID     Show vault status
  env set ID        Set vault (-e KEY=VALUE or --env-file FILE)
  env export ID     Export vault contents
  env delete ID     Delete vault

Image options:
  -l, --list        List all images
  --info ID         Get image details
  --delete ID       Delete an image
  --lock ID         Lock image to prevent deletion
  --unlock ID       Unlock image
  --owned           List images you own
  --shared          List images shared with you
  --public          List public images
  --publish ID      Publish image from service/snapshot (requires --source-type)
  --description TEXT    Description for published image (with --publish)
  --source-type TYPE    Source type: service or snapshot
  --visibility ID MODE  Set visibility: private, unlisted, or public
  --spawn ID        Spawn new service from image
  --clone ID        Clone an image
  --name NAME       Name for spawned service or cloned image
  --ports PORTS     Ports for spawned service
  --grant ID KEY    Grant API key access to image
  --revoke ID KEY   Revoke API key access to image
  --trusted ID      List API keys trusted for image
  --transfer ID KEY Transfer image ownership to API key

Snapshot options:
  -l, --list        List all snapshots
  --info ID         Get snapshot details
  --session ID      Create snapshot from session
  --service ID      Create snapshot from service
  --restore ID      Restore a snapshot
  --delete ID       Delete a snapshot
  --lock ID         Lock snapshot to prevent deletion
  --unlock ID       Unlock snapshot
  --clone ID        Clone snapshot to session/service
  --clone-type TYPE Clone target: session (default) or service
  --name NAME       Name for new snapshot or cloned resource
  --ports PORTS     Ports for service (with --clone --clone-type service)
  --shell NAME      Shell for session (with --clone --clone-type session)
  --hot             Hot snapshot (without stopping)

Key options:
  --buy-credit      Open browser to buy credit

Languages options:
  --json            Output as JSON array
''');
}

void main(List<String> arguments) async {
  var preIdx = 0;
  int? preAccount;
  while (preIdx < arguments.length) {
    final a = arguments[preIdx];
    if (a == '--account') {
      if (preIdx + 1 >= arguments.length) {
        stderr.writeln('${red}Error: --account requires a non-negative integer$reset');
        exit(1);
      }
      final parsedAcct = _parseAccountIndex(arguments[preIdx + 1]);
      if (parsedAcct == null) {
        stderr.writeln('${red}Error: --account must be a non-negative integer$reset');
        exit(1);
      }
      preAccount = parsedAcct;
      preIdx += 2;
    } else if (a.startsWith('--account=')) {
      final parsedAcct = _parseAccountIndex(a.substring('--account='.length));
      if (parsedAcct == null) {
        stderr.writeln('${red}Error: --account must be a non-negative integer$reset');
        exit(1);
      }
      preAccount = parsedAcct;
      preIdx += 1;
    } else {
      break;
    }
  }
  if (preIdx < arguments.length && arguments[preIdx] == 'paas') {
    final rc = await cmdPaas(arguments.sublist(preIdx + 1), preAccount: preAccount);
    await stdout.flush();
    exit(rc);
  }
  try {
    final args = parseArgs(arguments);

    if (args.command == 'session') {
      await cmdSession(args);
    } else if (args.command == 'service') {
      await cmdService(args);
    } else if (args.command == 'image') {
      await cmdImage(args);
    } else if (args.command == 'snapshot') {
      await cmdSnapshot(args);
    } else if (args.command == 'key') {
      await cmdKey(args);
    } else if (args.command == 'languages') {
      await cmdLanguages(args);
    } else if (args.sourceFile != null) {
      await cmdExecute(args);
    } else {
      printHelp();
      exit(1);
    }
  } catch (e) {
    stderr.writeln('${red}Error: $e$reset');
    exit(1);
  }
}
