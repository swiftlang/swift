// {"kind":"emit-silgen","original":"662d5048","signature":"swift::InFlightSubstitution::substType(swift::SubstitutableType*, unsigned int)","signatureNext":"TypeSubstituter::transformGenericTypeParamType"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
class a<b> {
  class c {
    var d = {
      var e: b
    }
  }
}
