# valkit

A production-grade Scala 3 library for fixed-income valuation, cash flow analysis, and yield curve construction.

`valkit` covers the quantitative building blocks needed for pricing bonds, computing risk sensitivities (duration, convexity), bootstrapping yield curves, and performing general discounted cash flow (DCF) analysis.

## Features

- **Day count conventions**: Actual/365, Actual/360, Actual/Actual (ISDA), 30/360 (US Bond Basis)
- **Business day calendars**: weekend/holiday filtering, business day arithmetic
- **Bond pricing**: dirty/clean price, yield-to-maturity (Newton-Raphson), accrued interest
- **Risk sensitivities**: Macaulay duration, modified duration, convexity (dollar and percentage)
- **Cash flow analysis**: NPV, IRR (Newton-Raphson), payback period
- **Yield curves**: linear and log-linear interpolation, discount factor extraction, forward rate calculation

## Quick Start

```scala
import valkit.*
import java.time.LocalDate

// Price a 5% semi-annual coupon bond
val bond = Bond(
  face        = 1000.0,
  couponRate  = 0.05,
  frequency   = 2,
  maturity    = LocalDate.of(2030, 6, 15),
  dayCount    = DayCount.Thirty360,
)

val settle   = LocalDate.of(2025, 6, 15)
val dirtyPx  = bond.dirtyPrice(settle, yield_ = 0.045)  // => ~1043.29
val cleanPx  = bond.cleanPrice(settle, yield_ = 0.045)
val ytm      = bond.yieldToMaturity(settle, dirtyPrice = 1043.29)

// Duration and convexity
val dur  = Duration.modified(bond, settle, yield_ = 0.045)
val conv = Duration.convexity(bond, settle, yield_ = 0.045)

// NPV of a project cash flow
val cashflows = Seq(
  (0.0, -100_000.0),
  (1.0,   35_000.0),
  (2.0,   45_000.0),
  (3.0,   40_000.0),
)
val npv = Cashflow.npv(cashflows, discountRate = 0.08)
val irr = Cashflow.irr(cashflows)

// Yield curve interpolation
val knots = Seq(0.25 -> 0.042, 0.5 -> 0.044, 1.0 -> 0.048, 2.0 -> 0.052, 5.0 -> 0.058)
val curve = YieldCurve(knots, Interpolation.LogLinear)
val r18m   = curve.rate(1.5)
val df2y   = curve.discountFactor(2.0)
val fwd    = curve.forwardRate(1.0, 2.0)
```

## Requirements

- Scala 3.3+
- JDK 17+
- sbt 1.9+

## License

Apache 2.0
