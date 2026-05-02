package valkit

import scala.math.{exp, pow, abs, log}

/** Discounted cash flow analysis: NPV, IRR, payback, and related metrics.
 *
 *  Cash flows are represented as `Seq[(Double, Double)]` pairs of
 *  (time_in_years, amount).  Time values must be non-negative; the initial
 *  investment is conventionally expressed as a negative cash flow at t=0.
 *
 *  All rate arguments are expressed as annual decimals (e.g. 0.08 for 8 %).
 */
object Cashflow:

  /** Net Present Value using continuous discounting.
   *
   *  NPV = Σ CF_i * exp(-r * t_i)
   *
   *  where r is the continuously compounded annual discount rate.
   *  A positive NPV indicates value creation at the given hurdle rate.
   *
   *  @param cashflows  Sequence of (time, amount) pairs, ordered by time.
   *  @param discountRate  Annual continuously compounded discount rate.
   */
  def npv(cashflows: Seq[(Double, Double)], discountRate: Double): Double =
    cashflows.foldLeft(0.0) { case (acc, (t, cf)) =>
      acc + cf * exp(-discountRate * t)
    }

  /** NPV using discrete (annually compounded) discounting.
   *
   *  Equivalent to `npv` but uses (1 + r)^t instead of exp(r*t).
   *  Use this when the discount rate is quoted on a periodic (non-continuous)
   *  basis, such as a WACC or cost of equity.
   */
  def npvDiscrete(cashflows: Seq[(Double, Double)], discountRate: Double): Double =
    cashflows.foldLeft(0.0) { case (acc, (t, cf)) =>
      acc + cf / pow(1 + discountRate, t)
    }

  /** Internal Rate of Return: the discount rate at which NPV = 0.
   *
   *  Solved via Newton-Raphson on the continuous-discounting NPV function.
   *  Returns `Double.NaN` if convergence is not achieved within `maxIter`
   *  iterations, which can occur for non-conventional cash flow streams
   *  with multiple sign changes.
   *
   *  @param cashflows  Cash flow stream; must have at least one sign change.
   *  @param guess      Initial yield guess (default 10 %).
   *  @param tol        Convergence tolerance on |NPV| (default 1e-9).
   *  @param maxIter    Maximum Newton-Raphson iterations.
   */
  def irr(
    cashflows: Seq[(Double, Double)],
    guess:     Double = 0.10,
    tol:       Double = 1e-9,
    maxIter:   Int    = 200,
  ): Double =
    var r    = guess
    var iter = 0
    while iter < maxIter do
      val f  = npv(cashflows, r)
      if abs(f) < tol then return r
      // Derivative of continuous-NPV w.r.t. r: d/dr Σ CF * e^{-r*t} = -Σ CF * e^{-r*t}
      val df = cashflows.foldLeft(0.0) { case (acc, (t, cf)) =>
        acc - cf * exp(-r * t)
      }
      if abs(df) < 1e-15 then return Double.NaN   // avoid division by near-zero
      r -= f / df
      iter += 1
    Double.NaN

  /** Modified Internal Rate of Return.
   *
   *  Addresses the reinvestment rate assumption of standard IRR by separating
   *  negative and positive cash flows:
   *   - Negative cash flows are discounted at `financeRate` to t=0.
   *   - Positive cash flows are compounded at `reinvestRate` to the terminal
   *     time horizon.
   *
   *  MIRR = (FV_positive / |PV_negative|)^(1/n) - 1
   *
   *  where n is the time horizon in years.
   */
  def mirr(
    cashflows:    Seq[(Double, Double)],
    financeRate:  Double,
    reinvestRate: Double,
  ): Double =
    val horizon = cashflows.map(_._1).max
    val pvNeg   = cashflows
      .filter(_._2 < 0)
      .foldLeft(0.0) { case (acc, (t, cf)) => acc + cf * exp(-financeRate * t) }
    val fvPos   = cashflows
      .filter(_._2 > 0)
      .foldLeft(0.0) { case (acc, (t, cf)) => acc + cf * exp(reinvestRate * (horizon - t)) }
    if pvNeg == 0 then Double.NaN
    else pow(fvPos / abs(pvNeg), 1.0 / horizon) - 1

  /** Payback period: the earliest time t at which the cumulative cash flow
   *  first becomes non-negative.
   *
   *  Cash flows are assumed to arrive at the discrete times listed; linear
   *  interpolation is used to estimate the exact crossing point within a period.
   *
   *  Returns `Double.PositiveInfinity` if the investment is never recovered.
   */
  def paybackPeriod(cashflows: Seq[(Double, Double)]): Double =
    val sorted   = cashflows.sortBy(_._1)
    var cumul    = 0.0
    var prevTime = 0.0
    var prevCumul = 0.0
    for (t, cf) <- sorted do
      cumul += cf
      if cumul >= 0 then
        // Interpolate within this period
        if prevCumul >= 0 then return prevTime   // already recovered before this step
        val slope = (cumul - prevCumul) / (t - prevTime)
        return prevTime - prevCumul / slope
      prevTime  = t
      prevCumul = cumul
    Double.PositiveInfinity

  /** Profitability Index: ratio of NPV of future cash flows to initial investment.
   *
   *  PI > 1 indicates the investment creates value.  Initial investment is taken
   *  as the absolute value of the first (presumably negative) cash flow.
   */
  def profitabilityIndex(cashflows: Seq[(Double, Double)], discountRate: Double): Double =
    val sorted  = cashflows.sortBy(_._1)
    val initial = sorted.headOption.map(_._2).getOrElse(0.0)
    if initial >= 0 then Double.NaN   // no initial outflow
    val future = sorted.tail
    val pvFuture = npvDiscrete(future, discountRate)
    pvFuture / abs(initial)
