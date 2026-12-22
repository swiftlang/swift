import CoreVegetable
import CoreSoup

public func dine() {
  let harvest = VegetableGarden().harvest
  let peppers = Basket.Peppers()
  let croutons = Basket.Croutons()
  _ = (harvest, peppers, croutons)
}
