// SPDX-License-Identifier: Apache-2.0

package chisel3

import chisel3.experimental.SourceInfo
import scala.quoted.*

private[chisel3] trait PrintfIntf { self: printf.type =>

  /** Prints a message in simulation
    *
    * Prints a message every cycle. If defined within the scope of a [[when]] block, the message
    * will only be printed on cycles that the when condition is true.
    *
    * Does not fire when in reset (defined as the encapsulating Module's reset). If your definition
    * of reset is not the encapsulating Module's reset, you will need to gate this externally.
    *
    * May be called outside of a Module (like defined in a function), uses the current default clock
    * and reset. These can be overriden with [[withClockAndReset]].
    *
    * ==Format Strings==
    *
    * This method expects a ''format string'' and an ''argument list'' in a similar style to printf
    * in C. The format string expects a [[scala.Predef.String String]] that may contain ''format
    * specifiers'' For example:
    * {{{
    *   printf("myWire has the value %d\n", myWire)
    * }}}
    * This prints the string "myWire has the value " followed by the current value of `myWire` (in
    * decimal, followed by a newline.
    *
    * There must be exactly as many arguments as there are format specifiers
    *
    * ===Format Specifiers===
    *
    * Format specifiers are prefixed by `%`. If you wish to print a literal `%`, use `%%`.
    *   - `%d` - Decimal
    *   - `%x` - Hexadecimal
    *   - `%b` - Binary
    *   - `%c` - 8-bit Character
    *   - `%n` - Name of a signal
    *   - `%N` - Full name of a leaf signal (in an aggregate)
    *   - `%%` - Literal percent
    *   - `%m` - Hierarchical name of the current module
    *   - `%T` - Simulation time
    *
    * @param fmt printf format string
    * @param data format string varargs containing data to print
    */
  inline def apply(fmt: String, data: Bits*)(using sourceInfo: SourceInfo): chisel3.printf.Printf = {
    ${ applyMacroImpl('fmt, 'data, 'sourceInfo, 'self) }
  }

  private def applyMacroImpl(
    fmt:        Expr[String],
    data:       Expr[Seq[Bits]],
    sourceInfo: Expr[SourceInfo],
    self:       Expr[printf.type]
  )(using Quotes): Expr[chisel3.printf.Printf] = {
    import quotes.reflect.*

    checkFormatString(fmt)

    '{ $self.apply(_root_.chisel3.Printable.pack($fmt, $data*))($sourceInfo) }
  }

  private def checkFormatString(fmt: Expr[String])(using Quotes): Unit = {
    import quotes.reflect.*

    val errorString = "The s-interpolator prints the Scala .toString of Data objects rather than the value " +
      "of the hardware wire during simulation. Use the cf-interpolator instead. If you want " +
      "an elaboration time print, use println."

    // Check if the format string contains s-interpolator
    fmt.asTerm match {
      case Inlined(_, _, Apply(Select(Apply(TypeApply(Select(Ident("StringContext"), "apply"), _), _), "s"), _)) =>
        report.error(errorString, fmt)
      case _ =>
        // Also check for Data types in concatenation (Scala 3 string interpolation)
        checkForChiselData(fmt.asTerm)
    }
  }

  private def checkForChiselData(tree: quotes.reflect.Term)(using Quotes): Unit = {
    import quotes.reflect.*

    val errorString = "The s-interpolator prints the Scala .toString of Data objects rather than the value " +
      "of the hardware wire during simulation. Use the cf-interpolator instead. If you want " +
      "an elaboration time print, use println."

    val chiselDataType = TypeRepr.of[chisel3.Data]

    tree match {
      case Apply(Select(lhs, "+"), List(rhs)) if lhs.tpe <:< chiselDataType || rhs.tpe <:< chiselDataType =>
        report.error(errorString, tree.asExpr)
      case Apply(Select(lhs, "+"), List(rhs)) =>
        checkForChiselData(lhs)
        checkForChiselData(rhs)
      case _ =>
        // Continue traversing
    }
  }
}
