package valkit

import munit.FunSuite
import java.time.LocalDate

class DayCountSpec extends FunSuite:

  test("Actual365: simple year fraction"):
    val yf = DayCount.Actual365.yearFraction(
      LocalDate.of(2024, 1, 1),
      LocalDate.of(2025, 1, 1),
    )
    assertEqualsDouble(yf, 366.0 / 365.0, 1e-10)

  test("Actual360: simple year fraction"):
    val yf = DayCount.Actual360.yearFraction(
      LocalDate.of(2024, 1, 1),
      LocalDate.of(2025, 1, 1),
    )
    assertEqualsDouble(yf, 366.0 / 360.0, 1e-10)

  test("Thirty360: standard mid-month period"):
    val yf = DayCount.Thirty360.yearFraction(
      LocalDate.of(2024, 1, 15),
      LocalDate.of(2024, 7, 15),
    )
    assertEqualsDouble(yf, 0.5, 1e-10)

  test("Thirty360E: full year"):
    val yf = DayCount.Thirty360E.yearFraction(
      LocalDate.of(2023, 1, 1),
      LocalDate.of(2024, 1, 1),
    )
    assertEqualsDouble(yf, 1.0, 1e-10)

  test("ActualActual: within single non-leap year"):
    val yf = DayCount.ActualActual.yearFraction(
      LocalDate.of(2023, 3, 1),
      LocalDate.of(2023, 9, 1),
    )
    assertEqualsDouble(yf, 184.0 / 365.0, 1e-10)


class BondPricingSpec extends FunSuite:

  private val settle   = LocalDate.of(2025, 6, 15)
  private val maturity = LocalDate.of(2030, 6, 15)
  private val bond     = Bond(
    face       = 1000.0,
    couponRate = 0.05,
    frequency  = 2,
    maturity   = maturity,
    dayCount   = DayCount.Thirty360,
  )

  test("bond priced at par when yield equals coupon"):
    val px = bond.dirtyPrice(settle, yield_ = 0.05)
    assertEqualsDouble(px, 1000.0, 0.5)

  test("bond priced above par when yield below coupon"):
    val px = bond.dirtyPrice(settle, yield_ = 0.04)
    assert(px > 1000.0, s"Expected premium pricing, got $px")

  test("bond priced below par when yield above coupon"):
    val px = bond.dirtyPrice(settle, yield_ = 0.06)
    assert(px < 1000.0, s"Expected discount pricing, got $px")

  test("clean price is dirty price minus accrued"):
    val dirty  = bond.dirtyPrice(settle, yield_ = 0.05)
    val accrued = bond.accruedInterest(settle)
    val clean  = bond.cleanPrice(settle, yield_ = 0.05)
    assertEqualsDouble(clean, dirty - accrued, 1e-8)

  test("round-trip: YTM from price then price from YTM"):
    val yield0 = 0.046
    val price  = bond.dirtyPrice(settle, yield_ = yield0)
    val ytm    = bond.yieldToMaturity(settle, dirtyPrice = price)
    assertEqualsDouble(ytm, yield0, 1e-7)


class DurationSpec extends FunSuite:

  private val settle   = LocalDate.of(2025, 6, 15)
  private val maturity = LocalDate.of(2035, 6, 15)
  private val bond     = Bond(1000.0, 0.04, 2, maturity, DayCount.Thirty360)

  test("modified duration is positive"):
    val d = Duration.modified(bond, settle, yield_ = 0.04)
    assert(d > 0, s"Duration should be positive, got $d")

  test("modified duration is less than Macaulay for positive yield"):
    val mac = Duration.macaulay(bond, settle, yield_ = 0.04)
    val mod = Duration.modified(bond, settle, yield_ = 0.04)
    assert(mod < mac, s"Modified ($mod) should be less than Macaulay ($mac)")

  test("DV01 is positive and small"):
    val dv01 = Duration.dv01(bond, settle, yield_ = 0.04)
    assert(dv01 > 0 && dv01 < 1.0, s"DV01=$dv01 out of expected range")

  test("convexity is positive"):
    val cx = Duration.convexity(bond, settle, yield_ = 0.04)
    assert(cx > 0, s"Convexity should be positive, got $cx")


class CashflowSpec extends FunSuite:

  private val flows = Seq(
    0.0 -> -100_000.0,
    1.0 ->   35_000.0,
    2.0 ->   45_000.0,
    3.0 ->   40_000.0,
  )

  test("npv is negative at very high discount rate"):
    val n = Cashflow.npv(flows, discountRate = 0.50)
    assert(n < 0, s"Expected negative NPV at 50% rate, got $n")

  test("npv is positive at zero discount rate"):
    val n = Cashflow.npv(flows, discountRate = 0.0)
    assertEqualsDouble(n, 20_000.0, 1.0)

  test("irr returns finite value for conventional cash flows"):
    val r = Cashflow.irr(flows)
    assert(!r.isNaN && !r.isInfinite, s"IRR should be finite, got $r")
    assert(r > 0 && r < 1.0, s"IRR=$r out of plausible range")

  test("npv at irr is approximately zero"):
    val r = Cashflow.irr(flows)
    if !r.isNaN then
      val n = Cashflow.npv(flows, r)
      assertEqualsDouble(n, 0.0, 1e-5)

  test("payback period is within horizon"):
    val pb = Cashflow.paybackPeriod(flows)
    assert(pb < 4.0 && pb > 0, s"Payback period $pb out of range")


class YieldCurveSpec extends FunSuite:

  private val knots = Seq(
    0.25 -> 0.040,
    0.50 -> 0.042,
    1.00 -> 0.045,
    2.00 -> 0.050,
    5.00 -> 0.055,
    10.0 -> 0.058,
  )

  test("rate at knot point matches input"):
    val curve = YieldCurve(knots)
    for (t, r) <- knots do
      assertEqualsDouble(curve.rate(t), r, 1e-12)

  test("interpolated rate is between bounding knots"):
    val curve = YieldCurve(knots)
    val r     = curve.rate(1.5)
    assert(r > 0.045 && r < 0.055, s"Rate $r at 1.5y not between 1y and 2y knots")

  test("discount factor at t=0 is 1"):
    val curve = YieldCurve(knots)
    assertEqualsDouble(curve.discountFactor(0.0), 1.0, 1e-10)

  test("discount factors are decreasing"):
    val curve = YieldCurve(knots)
    val dfs   = Seq(0.5, 1.0, 2.0, 5.0).map(curve.discountFactor)
    assert(dfs.zip(dfs.tail).forall { case (a, b) => a > b }, "DFs not monotonically decreasing")

  test("forward rate is positive"):
    val curve = YieldCurve(knots)
    val fwd   = curve.forwardRate(1.0, 2.0)
    assert(fwd > 0, s"Forward rate $fwd should be positive")


class CalendarSpec extends FunSuite:

  test("isBusinessDay: Monday is a business day"):
    val cal = Calendar()
    assert(cal.isBusinessDay(LocalDate.of(2025, 5, 5)))  // Monday

  test("isBusinessDay: Saturday is not a business day"):
    val cal = Calendar()
    assert(!cal.isBusinessDay(LocalDate.of(2025, 5, 3)))  // Saturday

  test("following: skips weekend"):
    val cal = Calendar()
    val fri = LocalDate.of(2025, 5, 2)   // Friday
    val sat = fri.plusDays(1)
    val mon = LocalDate.of(2025, 5, 5)
    assertEquals(cal.following(sat), mon)

  test("businessDaysBetween: Mon-Fri = 5"):
    val cal = Calendar()
    val mon = LocalDate.of(2025, 5, 5)
    val sat = LocalDate.of(2025, 5, 10)
    assertEquals(cal.businessDaysBetween(mon, sat), 5)

  test("addBusinessDays(monday, 5) = next monday"):
    val cal = Calendar()
    val mon = LocalDate.of(2025, 5, 5)
    assertEquals(cal.addBusinessDays(mon, 5), LocalDate.of(2025, 5, 12))
