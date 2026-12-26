// One slot of the table make-options builds: an option, with the path a
// caller sets it at and what the model says of it, or a value make-options
// derives, which has a slot alone. `default` is a reserved word, so the
// option's default is `dflt`; `example` is what a test gives a required one.
class OptionEntry {
  final int slot;
  final String? path;
  final String? home;
  final List<String> was;
  final bool active;
  final bool required;
  final bool secret;
  final String? retired;
  final OptionEarlier? earlier;
  final String? unused;
  final dynamic dflt;
  final dynamic example;
  final String? feature;
  final String? key;
  final dynamic Function(dynamic options)? derive;

  const OptionEntry({
    required this.slot,
    this.path,
    this.home,
    this.was = const <String>[],
    this.active = true,
    this.required = false,
    this.secret = false,
    this.retired,
    this.earlier,
    this.unused,
    this.dflt,
    this.example,
    this.feature,
    this.key,
    this.derive,
  });
}

// A form an option took before, at a path: a value of that kind there is
// refused with the code and the words that say what to pass now.
class OptionEarlier {
  final String at;
  final String from;
  final String code;
  final String text;

  const OptionEarlier({
    required this.at,
    required this.from,
    required this.code,
    required this.text,
  });
}
