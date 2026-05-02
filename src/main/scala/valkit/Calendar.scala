package valkit

import java.time.{LocalDate, DayOfWeek}
import java.time.temporal.ChronoUnit

/** A business day calendar combining weekend detection with a set of market
 *  holidays.
 *
 *  @param holidays  Set of specific dates treated as non-business days in
 *                   addition to Saturday and Sunday.
 */
final class Calendar(val holidays: Set[LocalDate] = Set.empty):

  /** True if `date` falls on a Saturday or Sunday. */
  def isWeekend(date: LocalDate): Boolean =
    val dow = date.getDayOfWeek
    dow == DayOfWeek.SATURDAY || dow == DayOfWeek.SUNDAY

  /** True if `date` is in the holiday list. */
  def isHoliday(date: LocalDate): Boolean = holidays.contains(date)

  /** True if `date` is neither a weekend nor a holiday. */
  def isBusinessDay(date: LocalDate): Boolean =
    !isWeekend(date) && !isHoliday(date)

  /** The next business day on or after `date`. */
  def following(date: LocalDate): LocalDate =
    var d = date
    while !isBusinessDay(d) do d = d.plusDays(1)
    d

  /** The previous business day on or before `date`. */
  def preceding(date: LocalDate): LocalDate =
    var d = date
    while !isBusinessDay(d) do d = d.minusDays(1)
    d

  /** Modified Following: next business day, unless it crosses into the next
   *  calendar month, in which case use the previous business day.
   */
  def modifiedFollowing(date: LocalDate): LocalDate =
    val f = following(date)
    if f.getMonth == date.getMonth then f else preceding(date)

  /** Apply a rolling convention to `date`. */
  def adjust(date: LocalDate, roll: RollConvention): LocalDate =
    roll match
      case RollConvention.Unadjusted        => date
      case RollConvention.Following         => following(date)
      case RollConvention.ModifiedFollowing => modifiedFollowing(date)
      case RollConvention.Preceding         => preceding(date)

  /** Add `n` business days to `date`.
   *
   *  Non-business-day inputs are not normalised before counting; the count
   *  begins from `date` itself if it happens to be a business day.
   */
  def addBusinessDays(date: LocalDate, n: Int): LocalDate =
    if n == 0 then return date
    var result    = date
    var remaining = n
    // Walk forward, decrementing the counter for each business day encountered.
    while remaining > 0 do
      if isBusinessDay(result) then remaining -= 1
      result = result.plusDays(1)
    result

  /** Number of business days in the half-open interval [start, end).
   *
   *  Counts business days starting from `start` up to but not including
   *  `end`.  Both endpoints must satisfy start <= end.
   */
  def businessDaysBetween(start: LocalDate, end: LocalDate): Int =
    require(!start.isAfter(end), s"start $start must not be after end $end")
    var count   = 0
    var current = start
    while current.isBefore(end) do
      if isBusinessDay(current) then count += 1
      current = current.plusDays(1)
    count

  /** Generate a schedule of coupon dates between `start` and `maturity`,
   *  adjusted by `roll`.  Coupons are generated backwards from `maturity`
   *  at the given frequency (number of periods per year).
   */
  def couponSchedule(
    start:    LocalDate,
    maturity: LocalDate,
    frequency: Int,
    roll:     RollConvention = RollConvention.ModifiedFollowing,
  ): Vector[LocalDate] =
    val monthStep = 12 / frequency
    val dates     = scala.collection.mutable.ArrayBuffer.empty[LocalDate]
    var current   = maturity
    while !current.isBefore(start) do
      dates += adjust(current, roll)
      current = current.minusMonths(monthStep)
    dates.toVector.sorted

object Calendar:
  /** A minimal NYSE calendar covering public holidays for 2020–2030.
   *  For production use, replace with a fully maintained holiday database.
   */
  val NYSE: Calendar = Calendar(
    Set(
      // New Year's Day
      LocalDate.of(2025, 1, 1),   LocalDate.of(2026, 1, 1),
      LocalDate.of(2027, 1, 1),   LocalDate.of(2028, 1, 1),
      // MLK Day (third Monday January)
      LocalDate.of(2025, 1, 20),  LocalDate.of(2026, 1, 19),
      LocalDate.of(2027, 1, 18),  LocalDate.of(2028, 1, 17),
      // Presidents Day (third Monday February)
      LocalDate.of(2025, 2, 17),  LocalDate.of(2026, 2, 16),
      LocalDate.of(2027, 2, 15),  LocalDate.of(2028, 2, 21),
      // Good Friday
      LocalDate.of(2025, 4, 18),  LocalDate.of(2026, 4, 3),
      LocalDate.of(2027, 3, 26),  LocalDate.of(2028, 4, 14),
      // Memorial Day (last Monday May)
      LocalDate.of(2025, 5, 26),  LocalDate.of(2026, 5, 25),
      LocalDate.of(2027, 5, 31),  LocalDate.of(2028, 5, 29),
      // Juneteenth
      LocalDate.of(2025, 6, 19),  LocalDate.of(2026, 6, 19),
      LocalDate.of(2027, 6, 18),  LocalDate.of(2028, 6, 19),
      // Independence Day
      LocalDate.of(2025, 7, 4),   LocalDate.of(2026, 7, 3),
      LocalDate.of(2027, 7, 5),   LocalDate.of(2028, 7, 4),
      // Labor Day (first Monday September)
      LocalDate.of(2025, 9, 1),   LocalDate.of(2026, 9, 7),
      LocalDate.of(2027, 9, 6),   LocalDate.of(2028, 9, 4),
      // Thanksgiving (fourth Thursday November)
      LocalDate.of(2025, 11, 27), LocalDate.of(2026, 11, 26),
      LocalDate.of(2027, 11, 25), LocalDate.of(2028, 11, 23),
      // Christmas
      LocalDate.of(2025, 12, 25), LocalDate.of(2026, 12, 25),
      LocalDate.of(2027, 12, 24), LocalDate.of(2028, 12, 25),
    )
  )
