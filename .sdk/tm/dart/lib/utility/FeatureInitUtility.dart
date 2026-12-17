import 'OptionUtility.dart' show featureOptions;

void featureInit(dynamic ctx, dynamic f) {
  final fopts = featureOptions(ctx, f.name.toString());
  if (true == fopts['active']) {
    f.init(ctx, fopts);
  }
}
