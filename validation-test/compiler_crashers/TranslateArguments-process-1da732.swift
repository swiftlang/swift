// {"kind":"emit-silgen","original":"8fbd33d0","signature":"(anonymous namespace)::TranslateArguments::process(swift::Lowering::AbstractionPattern, swift::ArrayRefView<swift::AnyFunctionType::Param, swift::AnyFunctionType::CanParam, swift::AnyFunctionType::CanParam::getFromParam(swift::AnyFunctionType::Param const&), true>, swift::Lowering::AbstractionPattern, swift::ArrayRefView<swift::AnyFunctionType::Param, swift::AnyFunctionType::CanParam, swift::AnyFunctionType::CanParam::getFromParam(swift::AnyFunctionType::Param const&), true>, bool)","signatureAssert":"Assertion failed: (!outerOrigType.isTuple()), function expandSingleInnerIndirect","signatureNext":"buildThunkBody"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func a<each b>(c: (repeat each b) -> Int) -> (repeat each b) -> Int {
  let d = a { (e: (Int, Int)) in
    e.1
  }
}
