import java.math.BigInteger

fun main(args: Array<String>) = benchmark {
    val n = args.firstOrNull()?.toInt() ?: 30
    var acc = BigInteger.ZERO
    var num = BigInteger.ONE
    var den = BigInteger.ONE
    var k = 0
    buildString {
        var emitted = 0
        while (emitted < n) {
            k++
            val factor = (2 * k + 1).toBigInteger()
            acc = (acc + num + num) * factor
            den *= factor
            num *= k.toBigInteger()
            if (acc < num) continue
            val test = acc + num * 3.toBigInteger()
            val digit = test / den
            if (digit != (test + num) / den) continue
            append(digit)
            emitted++
            if (emitted % 10 == 0 || emitted == n) {
                append(" ".repeat((10 - emitted % 10) % 10))
                appendLine("\t:$emitted")
            }
            acc = (acc - den * digit) * BigInteger.TEN
            num *= BigInteger.TEN
        }
    }
}
