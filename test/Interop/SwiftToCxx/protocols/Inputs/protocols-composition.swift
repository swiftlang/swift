public protocol Drawable {
    func draw() -> Int
}

public protocol Resizable {
    func resize(to factor: Int) -> Bool
}

public struct Widget: Drawable, Resizable {
    var size: Int
    public init(size: Int) { self.size = size }
    public func draw() -> Int { return size }
    public func resize(to factor: Int) -> Bool {
        return factor > 0 && factor <= size
    }
}

public func drawTwice(_ d: any Drawable) -> Int {
    return d.draw() + d.draw()
}

public func bestDrawable(_ a: any Drawable, _ b: any Drawable) -> any Drawable {
    return a.draw() >= b.draw() ? a : b
}

public func drawAndResize(_ x: any Drawable & Resizable) -> Int {
    return x.draw() + (x.resize(to: 3) ? 1 : 0)
}

public func makeDrawableAndResizable() -> any Drawable & Resizable {
    return Widget(size: 42)
}
