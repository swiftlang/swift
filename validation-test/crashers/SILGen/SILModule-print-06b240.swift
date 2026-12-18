// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-silgen","original":"576e1339","signature":"swift::SILModule::print(swift::SILPrintContext&, swift::ModuleDecl*, bool) const","signatureNext":"writeSIL"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -experimental-allow-module-with-compiler-errors %s
// REQUIRES: OS=macosx
import a
