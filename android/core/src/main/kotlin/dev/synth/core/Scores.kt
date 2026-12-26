package dev.synth.core

/** Both sides' match scores. A colon stands between them: a dash there looks like one more minus sign. */
fun scorePair(us: Int, them: Int): String = "${withMinus(us)} : ${withMinus(them)}"

private fun withMinus(points: Int): String = if (points < 0) "−${-points}" else "$points"
