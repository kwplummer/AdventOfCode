package zone.frog.advent.twentysix

import org.junit.jupiter.api.Test
import java.io.File

class Day3Test {
    private fun parse(): Set<IntPair> = File("../input/day3.txt").readText()
        .trim()
        .lines().withIndex()
        .flatMap { (y, line) ->
            line.withIndex()
                .filter { it.value == '#' }
                .map { (x, _) -> y to x }
        }
        .toSet()

    @Test
    internal fun partOne() {
        parse().let { points ->
            points.map { (topY, leftX) ->
                points
                    .filter { (y, x) -> y == topY && leftX < x }
                    .filter { (_, rightX) ->
                        val dist = rightX - leftX
                        (topY + dist to leftX) in points && (topY + dist to rightX) in points
                    }
                    .count()
            }.sum()
        }.let { println(it) }
    }


    fun makeSquare(
        topLeft: IntPair,
        topRight: IntPair,
        points: Set<IntPair>
    ): Set<Pair<Int, Int>>? {
        val distY = topRight.first - topLeft.first
        val distX = topRight.second - topLeft.second
        return setOf(
            topLeft.first to topLeft.second,
            topLeft.first + distY to topLeft.second + distX,
            topLeft.first + distX to topLeft.second - distY,
            topRight.first + distX to topRight.second - distY,
        ).takeIf { it.size == 4 && points.containsAll(it) }
    }

    @Test
    internal fun partTwo() {
        parse().let { points ->
            points.flatMap { topLeft ->
                points
                    .filter { it != topLeft }
                    .mapNotNull { topRight -> makeSquare(topLeft, topRight, points) }
            }
                .distinct()
                .count()
                .also { println(it) }
        }
    }
}
