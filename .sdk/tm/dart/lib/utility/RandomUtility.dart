import 'dart:math';

// Lowercase hex digits from the system's secure random source, never all
// zeros: a server takes a second request with a known key for the first one.
String randomHex(int digits) {
  final random = Random.secure();
  for (;;) {
    final out = StringBuffer();
    for (var i = 0; i < digits; i++) {
      out.write(random.nextInt(16).toRadixString(16));
    }
    final id = out.toString();
    if (id.contains(RegExp('[^0]'))) {
      return id;
    }
  }
}
