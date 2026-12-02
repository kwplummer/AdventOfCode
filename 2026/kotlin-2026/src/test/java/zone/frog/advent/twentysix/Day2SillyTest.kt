package zone.frog.advent.twentysix

import org.junit.jupiter.api.Test
import java.io.File
import kotlin.sequences.sequence

// This is intentionally silly. This is not at all an optimal approach.
class Day2SillyTest {
    val order = "roygbv"

    val input = order.let {
        val repeat = it.length
        sequence {
            var i = 0
            while (true) {
                yield(it[i])
                i = (i + 1) % repeat
            }
        }.iterator().withIndex().advance()
    }

    fun <T> Iterator<T>.advance(): Iterator<T> {
        next()
        return this
    }

    fun <T> Iterator<IndexedValue<T>>.indexOf(t: T): Int {
        while (hasNext()) {
            val next = next()
            if (next.value == t) {
                return next.index
            }
        }
        return -1
    }

    @Test
    internal fun partOne() = File("../input/day2.txt").readText().trim()
        .filter { order.contains(it) }
        .fold(0 to 0) { state, next ->
            val index = input.indexOf(next)
            state.first + (index - state.second) to index
        }
        .let { println(it.first) }
}