package power

// Linear regression by least squares, with a tiny ridge penalty for stability.
// Finds the weights b that make  X·b  as close as possible to  y, by solving
//   (XᵀX + λI) b = Xᵀy
// with Gaussian elimination. Small and exact: our models have at most ~50 inputs.
object Regression:

  def fit(x: Vector[Array[Double]], y: Vector[Double], lambda: Double = 1e-4): Option[Array[Double]] =
    if x.isEmpty || x.size != y.size then None
    else
      val k = x.head.length
      // Augmented matrix [XᵀX | Xᵀy]
      val a = Array.ofDim[Double](k, k + 1)
      x.iterator.zip(y.iterator).foreach { (row, yi) =>
        var i = 0
        while i < k do
          val ri = row(i)
          if ri != 0.0 then
            var j = 0
            while j < k do
              a(i)(j) += ri * row(j)
              j += 1
            a(i)(k) += ri * yi
          i += 1
      }
      // Ridge: scaled to the data so it only matters when inputs are nearly redundant
      val scale = math.max((0 until k).map(i => a(i)(i)).sum / k, 1e-12)
      (0 until k).foreach(i => a(i)(i) += lambda * scale)
      solve(a, k)

  // Gaussian elimination with partial pivoting
  private def solve(a: Array[Array[Double]], k: Int): Option[Array[Double]] =
    var ok = true
    var col = 0
    while ok && col < k do
      val pivot = (col until k).maxBy(r => math.abs(a(r)(col)))
      if math.abs(a(pivot)(col)) < 1e-12 then ok = false
      else
        val tmp = a(col); a(col) = a(pivot); a(pivot) = tmp
        (col + 1 until k).foreach { r =>
          val f = a(r)(col) / a(col)(col)
          if f != 0.0 then (col to k).foreach(c => a(r)(c) -= f * a(col)(c))
        }
      col += 1
    Option.when(ok) {
      val b = Array.ofDim[Double](k)
      (k - 1 to 0 by -1).foreach { r =>
        b(r) = (a(r)(k) - (r + 1 until k).map(c => a(r)(c) * b(c)).sum) / a(r)(r)
      }
      b
    }

  def predict(b: Array[Double], row: Array[Double]): Double =
    var s = 0.0
    var i = 0
    while i < b.length do
      s += b(i) * row(i)
      i += 1
    s
