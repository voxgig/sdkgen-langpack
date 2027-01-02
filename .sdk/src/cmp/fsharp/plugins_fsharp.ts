
import { each } from '@voxgig/sdkgen'

import { getModelPath } from '@voxgig/apidef'


type Group = {
  defs: Record<string, string>
  // Every file that the group takes, those that another group takes too.
  files: string[]
}

const sekreto = (defs: string[], ...files: string[]): Group => {
  const at = (file: string) => `feature/secrets/plugins/${file}.fs`
  return {
    defs: Object.fromEntries(defs.map((def) => ['Voxgig.Sekreto.Plugins.' + def, at(def.split('.')[0])])),
    files: files.map(at),
  }
}

const binary = (name: string, folder: string): Group => {
  const file = `feature/binary/plugin/${folder}/${name.replace('Session', '')}Plugin.fs`
  return { defs: { [`Binary${name}.plugin`]: file }, files: [file] }
}

// The plugins of a feature that this target ships, by the groups that a project
// switches on in its model.
const PLUGINS: Record<string, Record<string, Group>> = {
  secrets: {
    vault: sekreto(['Hashicorp.plugin', 'Boru.plugin'], 'Http', 'Child', 'Token', 'Hashicorp', 'Boru'),
    cloud: sekreto(['Gcpsecrets.plugin', 'Azuresecrets.plugin'], 'Http', 'Token', 'Gcpsecrets', 'Azuresecrets'),
    saas: sekreto(['Onepassword.plugin', 'Doppler.plugin', 'Infisical.plugin'],
      'Http', 'Token', 'Onepassword', 'Doppler', 'Infisical'),
    aws: sekreto(['Aws.awssecrets', 'Aws.awsparams'], 'Http', 'Token', 'Sigv4', 'Aws'),
    minivault: sekreto(['MiniVault.plugin'], 'Skmv', 'MiniVault'),
    secretspec: sekreto(['Secretspec.plugin'], 'Http', 'Child', 'Secretspec'),
  },
  binary: {
    stream: binary('Stream', 'stream'),
    fs: binary('Fs', 'fs'),
    resume: binary('Resume', 'resume'),
    digest: binary('Digest', 'digest'),
    'session-tus': binary('SessionTus', 'session-tus'),
    'session-rufh': binary('SessionRufh', 'session-rufh'),
  },
}


// This target's plugins that the model switches on, and a project's own for it.
function pluginDefs(feature: any): string[] {
  return each(feature.plugin).filter((plugin: any) => true === plugin.active)
    .flatMap((plugin: any) => Object.keys(
      { ...PLUGINS[feature.name]?.[plugin.key$]?.defs, ...plugin.def?.fsharp }))
}


// The shared parts of the documents read in a feature's model which of its groups a
// target ships, and that file names the bundled targets alone. This puts F# beside them.
function declarePlugins(model: any): void {
  for (const [feature, groups] of Object.entries(PLUGINS)) {
    const held = getModelPath(model, `main.kit.feature.${feature}.plugin`, { required: false }) || {}
    for (const [name, { defs }] of Object.entries(groups)) {
      if (null != held[name]) {
        held[name].def = { ...held[name].def, fsharp: { ...defs, ...held[name].def?.fsharp } }
      }
    }
  }
}


// The files of a group that is off, but for those that a group which is on takes.
function groupExcludes(model: any): RegExp[] {
  const isOn = (feature: string, group: string) =>
    null != getModelPath(model, `main.kit.feature.${feature}.plugin.${group}`, { required: false })
  const groups = Object.entries(PLUGINS).flatMap(([feature, all]) =>
    Object.entries(all).map(([name, { files }]) => ({ files, on: isOn(feature, name) })))
  const taken = groups.filter((group) => group.on).flatMap((group) => group.files)
  return [...new Set(groups.flatMap((group) => group.files))].filter((file) => !taken.includes(file))
    .map((file) => new RegExp('^' + file.replace(/\./g, '\\.') + '$'))
}


export {
  declarePlugins,
  groupExcludes,
  pluginDefs,
}
