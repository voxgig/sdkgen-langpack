// One slot of the table make-options builds: an option, with the path a
// caller sets it at and what the model says of it, or a value make-options
// derives, which has a slot alone. `default` is a reserved word, so the
// option's default is `dflt`.
class OptionEntry {
  final int slot;
  final String? path;
  final String? home;
  final List<String> was;
  final bool active;
  final bool required;
  final bool secret;
  final String? retired;
  final dynamic dflt;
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
    this.dflt,
    this.feature,
    this.key,
    this.derive,
  });
}
