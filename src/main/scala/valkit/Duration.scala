package valkit

import java.time.LocalDate
import scala.math.pow

/** Duration and convexity measures for fixed-income instruments.
 *
 *  All measures are computed analytically from the bond's cash flow schedule
 *  and the supplied yield-to-maturity.
 */
object Duration:

  /** Macaulay duration in years: the present-value-weighted average time to
   *  receive each cash flow.
   *
   *  Macaulay = (Σ t_i * PV(CF_i)) / DirtyPrice
   *
   *  where t_i is the time in years to cash flow i, and PV denotes discounting
   *  at the yield to maturity.
   */
  def macaulay(bond: Bond, settle: LocalDate, yield_ : Double): Double =
    val y      = yield_ / bond.frequency
    val dates  = bond.couponDates(settle)      // private — see note
    if dates.isEmpty then return 0.0
    val nextCoupon  = dates.head
    val step        = 12 / bond.frequency
    val prevCoupon  = nextCoupon.minusMonths(step)
    val periodDays  = java.time.temporal.ChronoUnit.DAYS.between(prevCoupon, nextCoupon).toDouble
    val elapsedDays = java.time.temporal.ChronoUnit.DAYS.between(prevCoupon, settle).toDouble
    val w           = elapsedDays / periodDays

    var weightedPv = 0.0
    var totalPv    = 0.0
    for i <- 0 until dates.length do
      val t        = (i + 1 - w) / bond.frequency    // time in years to this coupon
      val discount = pow(1 + y, -(i + 1 - w))
      val pv       = bond.coupon * discount
      weightedPv  += t * pv
      totalPv     += pv
    // Final cash flow: coupon + face
    val tFinal       = (dates.length - w) / bond.frequency
    val discountFinal = pow(1 + y, -(dates.length - w))
    weightedPv += tFinal * (bond.coupon + bond.face) * discountFinal
    totalPv    += (bond.coupon + bond.face) * discountFinal

    weightedPv / totalPv

  /** Modified duration: sensitivity of bond price to a parallel shift in yield.
   *
   *  Modified = Macaulay / (1 + yield)
   *
   *  For small yield changes Δy, the percentage price change is approximately
   *  −Modified * Δy.  Returns duration in years.
   */
  def modified(bond: Bond, settle: LocalDate, yield_ : Double): Double =
    val mac = macaulay(bond, settle, yield_)
    mac / (1 + yield_)

  /** Dollar duration (DV01): price change per 1 basis-point shift in yield.
   *
   *  DV01 = Modified * DirtyPrice * 0.0001
   */
  def dv01(bond: Bond, settle: LocalDate, yield_ : Double): Double =
    val mod   = modified(bond, settle, yield_)
    val dirty = bond.dirtyPrice(settle, yield_)
    mod * dirty * Constants.BasisPoints

  /** Convexity: the second-order sensitivity of price to yield changes.
   *
   *  Convexity = (1 / (P * (1 + y/f)^2)) * Σ t_i * (t_i + 1/f) * PV(CF_i)
   *
   *  Used to improve the duration approximation for large yield moves:
   *    ΔP/P ≈ −Modified * Δy + 0.5 * Convexity * (Δy)^2
   */
  def convexity(bond: Bond, settle: LocalDate, yield_ : Double): Double =
    val y      = yield_ / bond.frequency
    val dates  = bond.couponDates(settle)
    if dates.isEmpty then return 0.0
    val nextCoupon  = dates.head
    val step        = 12 / bond.frequency
    val prevCoupon  = nextCoupon.minusMonths(step)
    val periodDays  = java.time.temporal.ChronoUnit.DAYS.between(prevCoupon, nextCoupon).toDouble
    val elapsedDays = java.time.temporal.ChronoUnit.DAYS.between(prevCoupon, settle).toDouble
    val w           = elapsedDays / periodDays
    val dirty       = bond.dirtyPrice(settle, yield_)
    val freq        = bond.frequency.toDouble

    var cx = 0.0
    for i <- 0 until dates.length do
      val t        = (i + 1 - w) / freq
      val discount = pow(1 + y, -(i + 1 - w))
      val pv       = bond.coupon * discount
      cx          += t * (t + 1.0 / freq) * pv
    val tFinal        = (dates.length - w) / freq
    val discountFinal = pow(1 + y, -(dates.length - w))
    cx += tFinal * (tFinal + 1.0 / freq) * (bond.coupon + bond.face) * discountFinal

    // Scale by 1 / (P * (1+y)^2); divide by dirty price and annualise.
    cx / (dirty * pow(1 + y, 2))

extension (bond: Bond)
  /** Expose coupon dates for duration calculations.
   *  Mirrors the private helper with identical semantics.
   */
  private[valkit] def couponDates(settle: LocalDate): Vector[LocalDate] =
    val step = 12 / bond.frequency
    val buf  = scala.collection.mutable.ArrayBuffer.empty[LocalDate]
    var d    = bond.maturity
    while d.isAfter(settle) do
      buf += d
      d = d.minusMonths(step)
    buf.toVector.sorted
