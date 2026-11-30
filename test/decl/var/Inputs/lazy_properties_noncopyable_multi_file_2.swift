struct NC: ~Copyable {}

struct Holder: ~Copyable {
  lazy var value: NC = NC()
}
