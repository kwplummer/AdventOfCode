package zone.frog.advent.twentysix

import org.junit.jupiter.api.Test
import java.io.File

class Day2Test {
    val order = "roygbv"
    val doubled = order + order

    val distance = { from: Char, to: Char ->
        val fromIndex = doubled.indexOf(from)
        val toIndex = doubled.indexOf(to, startIndex = fromIndex + 1)
        toIndex - fromIndex
    }

    @Test
    internal fun partOne() = File("../input/day2.txt").readText().trim()
        .toList()
        .fold(0 to 'r') { state, next ->
            state.first + distance(state.second, next) to next
        }.first
        .let { println(it) }

    // Take the input, sort it by furthest distance from 'r', then do the part-1 check.
    @Test
    internal fun partTwo() = File("../input/day2.txt").readText().trim()
        .toList()
        .sortedWith { l, r -> distance('r', r) - distance('r', l) }
        .fold(0 to 'r') { state, next ->
            state.first + distance(state.second, next) to next
        }.first
        .let { println(it) }

    @Test
    internal fun partTwoLmao() = println((File("../input/day2.txt").readText().trim().length * 6 - 5))

}