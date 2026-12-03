import java.io.File

fun main() {
    val input = File("input/aoc_2026_d1.txt").readLines()

    var answer1: Int = input
            .groupBy { it }
            .map { (k, v) -> k.toInt() to v.size }
            .sortedByDescending { it.second }
            .map { it.first }
            .take(3)
            .foldRight(1, Int::times)

    var answer2: Int = input
        .groupBy { it }
        .map { (k, v) -> k.toInt() to v.size }
        .sortedBy { it.second }
        .map { it.first }
        .take(3)
        .foldRight(1, Int::times)

    println("Result part1: $answer1")
    println("Result part2: $answer2")
}
