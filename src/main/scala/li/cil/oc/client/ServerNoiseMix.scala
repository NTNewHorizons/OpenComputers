package li.cil.oc.client

// Sum acoustic power and its direction separately. Opposing racks cancel
// direction, but their power remains audible in the diffuse stereo loop.
final class ServerNoiseMix {
  var power, x, y, z = 0.0

  def clear(): Unit = {
    power = 0
    x = 0
    y = 0
    z = 0
  }

  def add(dx: Double, dy: Double, dz: Double, count: Int): Unit = {
    val distanceSq = dx * dx + dy * dy + dz * dz
    if (distanceSq < 16 * 16) {
      val distance = math.sqrt(distanceSq)
      val gain = 1 - distance / 16
      val contribution = count * gain * gain
      power += contribution
      // Fade direction out inside the block instead of flipping at its center.
      val weight = contribution / math.max(0.5, distance)
      x += dx * weight
      y += dy * weight
      z += dz * weight
    }
  }

  def directPower: Double = math.min(power, math.sqrt(x * x + y * y + z * z))
}
