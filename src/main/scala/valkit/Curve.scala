package valkit

import scala.math.{exp, log, pow}

/** A spot yield curve constructed from a set of (maturity, zero-rate) knot
 *  points.
 *
 *  Zero rates are expressed as annual continuously compounded rates unless
 *  `compounding` is overridden.  Discount factors are derived as
 *  df(t) = exp(-r(t) * t).
 *
 *  @param knots         Sequence of (time_in_years, zero_rate) pairs, must be
 *                       sorted in ascending time order with no duplicate maturities.
 *  @param method        Interpolation method between knot points.
 *  @param compounding   Compounding convention for the input zero rates.
 *                       Defaults to continuous.
 *  @param extrap        If true, flat extrapolation is used beyond the last
 *                       knot; if false an exception is thrown.
 */
final class YieldCurve(
  val knots:       Seq[(Double, Double)],
  val method:      Interpolation       = Interpolation.LogLinear,
  val compounding: Compounding         = Compounding.Continuous,
  val extrap:      Boolean             = true,
):
  require(knots.nonEmpty, "Curve must have at least one knot point")
  require(
    knots.zip(knots.tail).forall { case ((t1, _), (t2, _)) => t1 < t2 },
    "Knot points must be strictly increasing in time",
  )

  private val ts: Array[Double] = knots.map(_._1).toArray
  private val rs: Array[Double] = knots.map(_._2).toArray

  /** Spot zero rate at maturity `t`. */
  def rate(t: Double): Double =
    require(t >= 0, s"Maturity must be non-negative, got $t")
    if t == 0 then return rs.head
    val idx = interpolationBracket(t)
    if idx < 0 then
      if extrap then rs.head else throw new IllegalArgumentException(s"$t is before first knot ${ts.head}")
    else if idx >= ts.length - 1 then
      if extrap then rs.last else throw new IllegalArgumentException(s"$t is beyond last knot ${ts.last}")
    else
      val (t1, r1) = (ts(idx), rs(idx))
      val (t2, r2) = (ts(idx + 1), rs(idx + 1))
      interpolate(t, t1, r1, t2, r2)

  /** Discount factor at maturity `t`: df(t) = exp(-r(t) * t). */
  def discountFactor(t: Double): Double =
    val r = rate(t)
    compounding match
      case Compounding.Continuous => exp(-r * t)
      case Compounding.Discrete   => pow(1 + r, -t)
      case Compounding.Simple     => 1.0 / (1 + r * t)

  /** Continuously compounded instantaneous forward rate over [t1, t2].
   *
   *  f(t1, t2) = (r2*t2 - r1*t1) / (t2 - t1)
   *
   *  For a continuous curve this is the standard forward-rate formula derived
   *  from the no-arbitrage condition on discount factors.
   */
  def forwardRate(t1: Double, t2: Double): Double =
    require(t2 > t1, s"t2 ($t2) must be greater than t1 ($t1)")
    val r1 = rate(t1);  val r2 = rate(t2)
    (r2 * t2 - r1 * t1) / (t2 - t1)

  /** Par yield at maturity `n` years, for a bond paying annual coupons. */
  def parYield(n: Double, frequency: Int = 2): Double =
    val step    = 1.0 / frequency
    val periods = (n / step).round.toInt
    val dfs     = (1 to periods).map(i => discountFactor(i * step))
    val sumDfs  = dfs.sum
    val dfFinal = dfs.last
    // Par yield: solve for coupon rate c such that price == par.
    // 1 = c/freq * Σ df_i + df_n  =>  c = freq * (1 - df_n) / Σ df_i
    frequency * (1 - dfFinal) / sumDfs

  private def interpolationBracket(t: Double): Int =
    var lo = 0
    var hi = ts.length - 1
    if t < ts(lo) then return -1
    if t >= ts(hi) then return hi
    while hi - lo > 1 do
      val mid = (lo + hi) / 2
      if ts(mid) <= t then lo = mid else hi = mid
    lo

  private def interpolate(t: Double, t1: Double, r1: Double, t2: Double, r2: Double): Double =
    method match
      case Interpolation.Linear =>
        r1 + (t - t1) / (t2 - t1) * (r2 - r1)

      case Interpolation.LogLinear =>
        // Log-linear discount factor interpolation: constant forward-rate assumption.
        // df(t) is log-linearly interpolated between df(t1) and df(t2).
        val w = (t - t1) / (t2 - t1)
        // Recover the zero rate from the interpolated log discount factor.
        exp(log(r1) + w * (log(r2) - log(r1)))

object YieldCurve:

  /** Bootstrap a zero curve from a sequence of (maturity, par_rate) instrument
   *  quotes using iterative bootstrapping.
   *
   *  Each instrument is assumed to be a bullet bond paying semi-annual coupons
   *  at `parRate` on face value 1.  The shortest maturity is treated as a
   *  simple deposit (single cash flow at maturity).
   */
  def bootstrap(
    parQuotes:  Seq[(Double, Double)],
    method:     Interpolation = Interpolation.LogLinear,
    compounding: Compounding  = Compounding.Continuous,
  ): YieldCurve =
    val sorted = parQuotes.sortBy(_._1)
    val knots  = scala.collection.mutable.ArrayBuffer.empty[(Double, Double)]

    for (maturity, parRate) <- sorted do
      val freq     = 2
      val step     = 1.0 / freq
      val periods  = (maturity / step).round.toInt
      val coupon   = parRate / freq

      if knots.isEmpty then
        // First instrument: deposit — simple zero rate
        val z = parRate
        knots += (maturity -> z)
      else
        // Build partial curve from existing knots for discounting prior coupons.
        val partialCurve = YieldCurve(knots.toSeq, method, compounding)
        var sumDiscounted = 0.0
        for i <- 1 until periods do
          sumDiscounted += coupon * partialCurve.discountFactor(i * step)
        // Solve for the zero rate at `maturity` such that price = 1.
        // 1 = sumDiscounted + (1 + coupon) * df(T)  =>  df(T) = (1 - sumDiscounted) / (1 + coupon)
        val dfT = (1 - sumDiscounted) / (1 + coupon)
        val zT  = compounding match
          case Compounding.Continuous => -log(dfT) / maturity
          case Compounding.Discrete   => pow(1.0 / dfT, 1.0 / maturity) - 1
          case Compounding.Simple     => (1.0 / dfT - 1) / maturity
        knots += (maturity -> zT)

    YieldCurve(knots.toSeq, method, compounding)
