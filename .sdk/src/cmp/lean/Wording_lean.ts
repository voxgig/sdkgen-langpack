import type { ErrorsWording, StationWording, Wording } from '@voxgig/sdkgen'


// The SDK has no raw request, so it has no words for one.
const errors: ErrorsWording = {
  error: () => ({
    code: 'getprop err (.str "code") .noval', status: 'getprop err (.str "status") .noval',
    missing: 'SdkUtility.errNotFound err', message: 'getprop err (.str "message") .noval',
    reach: 'The control map\'s `err` says what failed. Read it in `SIO`:',
  }),
}


const station: StationWording = {
  port: false,
}


const WORDING: Wording = {
  errors,
  station,
}


export {
  WORDING,
}
