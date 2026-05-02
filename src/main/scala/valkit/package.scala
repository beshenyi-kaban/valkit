package valkit

/** Interpolation method for yield curve construction. */
enum Interpolation:
  case Linear
  case LogLinear

/** Business day rolling conventions. */
enum RollConvention:
  /** Unadjusted — use the date as-is even if it falls on a non-business day. */
  case Unadjusted
  /** Following — roll to the next business day. */
  case Following
  /** Modified Following — roll to the next business day unless that crosses
   *  into the next month, in which case roll back to the previous business day. */
  case ModifiedFollowing
  /** Preceding — roll to the previous business day. */
  case Preceding

/** Compounding conventions for rate conversions. */
enum Compounding:
  case Discrete
  case Continuous
  case Simple

object Constants:
  val BasisPoints: Double = 0.0001
  val PerCent: Double     = 0.01
