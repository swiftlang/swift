// {"kind":"emit-silgen","signature":"swift::Lowering::CleanupManager::emitCleanups(swift::DiverseStackBase::stable_iterator, swift::CleanupLocation, swift::Lowering::ForUnwind_t, bool)","signatureAssert":"Assertion failed: ((access.isFinished() || access.getCleanup() != handle) && \"popping active formal-evaluation cleanup\"), function checkCleanupDeactivation","signatureNext":"Lowering::Scope::popImpl"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
func a() {
  if case borrowing b = 0 {
  }
}
