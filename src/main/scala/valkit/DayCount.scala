package valkit

import java.time.LocalDate
import java.time.temporal.ChronoUnit

/** Day count conventions for computing year fractions between two dates.
 *
 *  Implementations follow ISDA 2006 Definitions §4.16 and related market
 *  standards.  A year fraction is always computed over the half-open interval
 *  [start, end).
 */
sealed trait DayCount:
  /** Year fraction between `start` (inclusive) and `end` (exclusive). */
  def yearFraction(start: LocalDate, end: LocalDate): Double

  /** Days between `start` and `end` as a plain integer. */
  def daysBetween(start: LocalDate, end: LocalDate): Long =
    ChronoUnit.DAYS.between(start, end)

object DayCount:

  /** Actual/365 Fixed — actual calendar days over a fixed 365-day year.
   *
   *  Common in GBP money markets, Japanese Government Bonds, and some
   *  Australian instruments.  Leap days are counted but the denominator
   *  is always 365.
   */
  case object Actual365 extends DayCount:
    def yearFraction(start: LocalDate, end: LocalDate): Double =
      ChronoUnit.DAYS.between(start, end) / 365.0

  /** Actual/360 — actual calendar days over a fixed 360-day year.
   *
   *  Standard for USD LIBOR deposits, EURIBOR, most money market instruments,
   *  and FRAs.  Produces slightly longer year fractions than Actual/365.
   */
  case object Actual360 extends DayCount:
    def yearFraction(start: LocalDate, end: LocalDate): Double =
      ChronoUnit.DAYS.between(start, end) / 360.0

  /** Actual/Actual (ISDA) — actual days in each calendar year as denominator.
   *
   *  Each portion of the period that falls within a given calendar year is
   *  divided by the actual number of days in that year (365 or 366).
   *  Required for US Treasury notes/bonds and many sovereign debt instruments.
   */
  case object ActualActual extends DayCount:
    def yearFraction(start: LocalDate, end: LocalDate): Double =
      if start == end then 0.0
      else
        var current = start
        var total   = 0.0
        // Accumulate fractional years for each calendar year spanned.
        while current.getYear < end.getYear do
          val nextYearStart = LocalDate.of(current.getYear + 1, 1, 1)
          // Denominator: actual days in the calendar year containing this segment.
          val daysInYear = if start.isLeapYear then 366.0 else 365.0
          total += ChronoUnit.DAYS.between(current, nextYearStart) / daysInYear
          current = nextYearStart
        // Final partial year
        val daysInFinalYear = if end.isLeapYear then 366.0 else 365.0
        total += ChronoUnit.DAYS.between(current, end) / daysInFinalYear
        total

  /** 30/360 (US Bond Basis) — each month treated as 30 days, year as 360 days.
   *
   *  Applies the end-of-month rule per ISDA 2006 §4.16(f): if the start day
   *  is 31 it is set to 30; if the end day is 31 it is set to 30 as well,
   *  preserving symmetry for month-end rolls.
   *
   *  Widely used for US corporate bonds, agency bonds, and municipal bonds.
   */
  case object Thirty360 extends DayCount:
    def yearFraction(start: LocalDate, end: LocalDate): Double =
      val y1 = start.getYear;  val m1 = start.getMonthValue;  var d1 = start.getDayOfMonth
      val y2 = end.getYear;    val m2 = end.getMonthValue;    var d2 = end.getDayOfMonth
      // Apply end-of-month adjustment per ISDA 2006 §4.16(f)
      if d1 == 31 then d1 = 30
      if d2 == 31 then d2 = 30
      (360 * (y2 - y1) + 30 * (m2 - m1) + (d2 - d1)) / 360.0

  /** 30E/360 (Eurobond Basis) — European variant that always caps both
   *  day counts at 30, regardless of the start day value.
   *
   *  Common for Euro-denominated bonds and some swap conventions.
   */
  case object Thirty360E extends DayCount:
    def yearFraction(start: LocalDate, end: LocalDate): Double =
      val y1 = start.getYear;  val m1 = start.getMonthValue
      val y2 = end.getYear;    val m2 = end.getMonthValue
      val d1 = math.min(start.getDayOfMonth, 30)
      val d2 = math.min(end.getDayOfMonth, 30)
      (360 * (y2 - y1) + 30 * (m2 - m1) + (d2 - d1)) / 360.0
