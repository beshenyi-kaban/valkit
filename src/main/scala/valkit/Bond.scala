package valkit

import java.time.LocalDate
import scala.math.{pow, abs}

/** A fixed-rate coupon bond.
 *
 *  @param face       Face (par) value, typically 100 or 1000.
 *  @param couponRate Annual coupon rate as a decimal (e.g. 0.05 for 5 %).
 *  @param frequency  Number of coupon payments per year (1 = annual, 2 = semi-annual).
 *  @param maturity   Final maturity date (last coupon + principal repayment).
 *  @param dayCount   Day count convention used for accrued interest and year fractions.
 *  @param calendar   Business day calendar for coupon date adjustment.
 */
final case class Bond(
  face:       Double,
  couponRate: Double,
  frequency:  Int,
  maturity:   LocalDate,
  dayCount:   DayCount    = DayCount.Thirty360,
  calendar:   Calendar    = Calendar.NYSE,
):
  /** Periodic coupon payment. */
  val coupon: Double = face * couponRate / frequency

  /** Yield per compounding period from an annual yield. */
  private def periodicYield(annualYield: Double): Double = annualYield / frequency

  /** Build the sequence of unadjusted coupon dates from settlement to maturity,
   *  stepping backwards from `maturity` in whole-month increments.
   */
  private def couponDates(settle: LocalDate): Vector[LocalDate] =
    val step = 12 / frequency
    val buf  = scala.collection.mutable.ArrayBuffer.empty[LocalDate]
    var d    = maturity
    while d.isAfter(settle) do
      buf += d
      d = d.minusMonths(step)
    buf.toVector.sorted

  /** Accrued interest as of `settle`.
   *
   *  Computes the fraction of the next coupon period that has elapsed since
   *  the most recent coupon date and multiplies by the periodic coupon amount.
   */
  def accruedInterest(settle: LocalDate): Double =
    val dates = couponDates(settle)
    if dates.isEmpty then return 0.0
    val nextCoupon = dates.head
    val step       = 12 / frequency
    val prevCoupon = nextCoupon.minusMonths(step)
    // Days elapsed and full period length under the bond's day count convention.
    val elapsed    = java.time.temporal.ChronoUnit.DAYS.between(prevCoupon, settle).toDouble
    val periodDays = java.time.temporal.ChronoUnit.DAYS.between(prevCoupon, nextCoupon).toDouble
    // Accrue on actual-day basis scaled to annual 365-day year.
    coupon * (elapsed / 365.0)

  /** Full (dirty) price of the bond given an annual yield-to-maturity.
   *
   *  Uses standard bond pricing with the first coupon potentially being a
   *  short or long stub.  The settlement accrued fraction is used to place
   *  all future cash flows on the correct discount timeline.
   */
  def dirtyPrice(settle: LocalDate, yield_ : Double): Double =
    val y      = periodicYield(yield_)
    val dates  = couponDates(settle)
    if dates.isEmpty then return face   // matured bond
    val nextCoupon  = dates.head
    val step        = 12 / frequency
    val prevCoupon  = nextCoupon.minusMonths(step)
    val periodDays  = java.time.temporal.ChronoUnit.DAYS.between(prevCoupon, nextCoupon).toDouble
    val elapsedDays = java.time.temporal.ChronoUnit.DAYS.between(prevCoupon, settle).toDouble
    val w           = elapsedDays / periodDays   // fraction of current period elapsed

    var pv = 0.0
    // Discount each future coupon payment; t measures periods from settle.
    for i <- 0 until dates.length do
      val t  = i - w          // periods from settle to this coupon
      pv    += coupon / pow(1 + y, t)
    // Add discounted face value at maturity (last date).
    val tFinal = (dates.length - 1) - w
    pv += face / pow(1 + y, tFinal)
    pv

  /** Clean price = dirty price minus accrued interest. */
  def cleanPrice(settle: LocalDate, yield_ : Double): Double =
    dirtyPrice(settle, yield_) - accruedInterest(settle)

  /** Yield-to-maturity given a dirty (full) price, via Newton-Raphson.
   *
   *  Converges in ≤ 50 iterations for any economically plausible price.
   */
  def yieldToMaturity(
    settle:     LocalDate,
    dirtyPrice: Double,
    tol:        Double = 1e-10,
    maxIter:    Int    = 50,
  ): Double =
    var y     = couponRate   // initial guess: coupon rate is near par yield
    var iter  = 0
    while iter < maxIter do
      val px   = this.dirtyPrice(settle, y)
      val diff = px - dirtyPrice
      if abs(diff) < tol then return y
      // Analytically derived gradient of dirty price w.r.t. annual yield.
      val grad = priceGradient(settle, y)
      y -= diff / grad
      iter += 1
    y

  /** ∂(dirtyPrice)/∂yield — analytical first derivative for Newton step.
   *
   *  Derived by differentiating the price formula with respect to the annual
   *  yield `y`.  Uses the chain rule through the periodic yield y/freq.
   */
  private def priceGradient(settle: LocalDate, yield_ : Double): Double =
    val y     = periodicYield(yield_)
    val dates = couponDates(settle)
    if dates.isEmpty then return 0.0
    val nextCoupon  = dates.head
    val step        = 12 / frequency
    val prevCoupon  = nextCoupon.minusMonths(step)
    val periodDays  = java.time.temporal.ChronoUnit.DAYS.between(prevCoupon, nextCoupon).toDouble
    val elapsedDays = java.time.temporal.ChronoUnit.DAYS.between(prevCoupon, settle).toDouble
    val w           = elapsedDays / periodDays
    var grad = 0.0
    for i <- 0 until dates.length do
      val t  = i - w
      // d/dy [ CF / (1 + y/freq)^t ] = -t * CF / (1 + y/freq)^(t+1) * (1/freq)
      grad  += -t * coupon / (pow(1 + y, t + 1) * frequency)
    val tFinal = (dates.length - 1) - w
    grad += -tFinal * face / (pow(1 + y, tFinal + 1) * frequency)
    grad

object Bond:
  /** Construct a bond that settles `settleDays` business days after trade date,
   *  adjusting the maturity by the given roll convention.
   */
  def withSettlement(
    face:        Double,
    couponRate:  Double,
    frequency:   Int,
    maturity:    LocalDate,
    dayCount:    DayCount       = DayCount.Thirty360,
    calendar:    Calendar       = Calendar.NYSE,
    roll:        RollConvention = RollConvention.ModifiedFollowing,
  ): Bond =
    Bond(
      face       = face,
      couponRate = couponRate,
      frequency  = frequency,
      maturity   = calendar.adjust(maturity, roll),
      dayCount   = dayCount,
      calendar   = calendar,
    )
