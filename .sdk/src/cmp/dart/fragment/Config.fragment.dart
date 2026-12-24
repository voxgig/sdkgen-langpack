import 'feature/base/BaseFeature.dart';
// #ImportFeatures
// #ImportPlugins

// ignore: non_constant_identifier_names
final Map<String, BaseFeature Function()> FEATURE_CLASS = {
  // #FeatureClasses
};

// Per-feature plugin DEFINITIONS (voxgig/plugin `Definition` values), from
// the model's active plugin groups. A feature that takes a `plugins` option
// (secrets over sekreto) reads its own entry; a feature with no plugins has
// none. The named `show` imports above make each definition statically
// reachable, so an SDK carries exactly the plugin libraries its model
// selects - the same leanness the old side-effect registry bought, without
// a registry.
//
// Emitted UNCONDITIONALLY, empty when no group is active: SecretsFeature
// imports this name, and the feature source can be present in a tree whose
// model selects no plugin group at all. An emission conditional on the map
// having entries would make that tree fail `dart analyze`.
//
// ignore: non_constant_identifier_names
final Map<String, List<dynamic>> FEATURE_PLUGINS = <String, List<dynamic>>{
  // #FeaturePlugins
};

class Config {
  BaseFeature makeFeature(String fn) {
    final fc = FEATURE_CLASS[fn];
    if (null == fc) {
      // TODO: errors etc
      throw StateError('Unknown feature: ' + fn);
    }
    return fc();
  }

  // False for a feature added at runtime via options.extend (station's
  // adopt path) - the constructor uses this to skip makeFeature for names
  // no generated class backs.
  bool hasFeature(String fn) => null != FEATURE_CLASS[fn];

  final Map<String, dynamic> main = <String, dynamic>{
    'name': 'ProjectName',
    // #MainMeta
  };

  final Map<String, dynamic> feature = <String, dynamic>{
    // #FeatureConfigs
  };

  // Rendered whole from the canonical config definition rather than assembled
  // slot by slot. Assembling it here meant `options.server` - the OpenAPI
  // server-variable defaults - was simply absent from this branch, so a
  // templated server URL produced a different config either side of the
  // threshold.
  final Map<String, dynamic> options = 'OPTIONSMAP';

  // The options a client is refused without.
  final List<dynamic> credential = 'CREDENTIALLIST';

  // The options that set the credential.
  final List<dynamic> needs = 'NEEDSLIST';

  // The servers a caller names, each with its URL and variables.
  final List<dynamic> servers = 'SERVERSLIST';

  // The security schemes a client can choose, the primary first.
  final List<dynamic> schemes = 'SCHEMESLIST';

  // The sets of schemes a client can send, each with its schemes' placements.
  final List<dynamic> sets = 'SETSLIST';

  final Map<String, dynamic> entity = 'ENTITYMAP';

  // The pipeline context carries the config as a plain map.
  Map<String, dynamic> toMap() => <String, dynamic>{
        'main': main,
        'feature': feature,
        'options': options,
        'credential': credential,
        'needs': needs,
        'servers': servers,
        'schemes': schemes,
        'sets': sets,
        'entity': entity,
      };
}

final config = Config();
