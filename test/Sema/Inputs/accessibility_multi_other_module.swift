public struct PrivateConformance : PrivateProtocol, FilePrivateProtocol {}

private protocol PrivateProtocol {}

extension PrivateProtocol {
  public func publicExtensionMember() {}

  internal func internalExtensionMember() {}
}

fileprivate protocol FilePrivateProtocol {}

extension FilePrivateProtocol {
  public func publicFPExtensionMember() {}

  internal func internalFPExtensionMember() {}
}


public struct InternalConformance : InternalProtocol {}

internal protocol InternalProtocol {}

extension InternalProtocol {
  public func publicExtensionMember() {}

  internal func internalExtensionMember() {}
}
