package zone.frog.advent.twentysix

import org.junit.jupiter.api.Test
import java.io.File

class Day1Test {
    @Test
    internal fun testOne() {
        File("../input/day1.txt").readLines()
            .fold(HashMap<String, Int>()) { l, r -> l.compute(r) { l, r -> (r ?: 0) + 1 }; l }
            .entries
            .sortedByDescending { it.value }
            .take(3)
            .map { it.key.toInt() }
            .reduce(Int::times)
            .also { println(it) }
    }

    // More readable, but maybe slower as it allocates two maps plus one list per key just to get the count.
    @Test
    internal fun testOneAlt() {
        File("../input/day1.txt").readLines()
            .groupingBy { it } // Map<String, List<String>>
            .eachCount() // Map<String, Int>, where values is the count of each item.
            .entries
            .sortedByDescending { it.value }
            .take(3)
            .map { it.key.toInt() }
            .reduce(Int::times)
            .also { println(it) }
    }

    @Test
    internal fun testTwo() {
        // Same as testOne, just with a different sort.
        File("../input/day1.txt").readLines()
            .fold(HashMap<String, Int>()) { l, r -> l.compute(r) { l, r -> (r ?: 0) + 1 }; l }
            .entries
            .sortedBy { it.value }
            .take(3)
            .map { it.key.toInt() }
            .reduce(Int::times)
            .also { println(it) }
    }
}