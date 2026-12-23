package dev.synth.app.ui

import android.view.accessibility.AccessibilityManager
import androidx.compose.foundation.focusable
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.absoluteOffset
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.size
import androidx.compose.runtime.Composable
import androidx.compose.runtime.DisposableEffect
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.getValue
import androidx.compose.runtime.key
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.setValue
import androidx.compose.runtime.staticCompositionLocalOf
import androidx.compose.ui.Modifier
import androidx.compose.ui.focus.FocusRequester
import androidx.compose.ui.focus.focusRequester
import androidx.compose.ui.platform.LocalContext
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.semantics.Role
import androidx.compose.ui.semantics.clearAndSetSemantics
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.disabled
import androidx.compose.ui.semantics.hideFromAccessibility
import androidx.compose.ui.semantics.isTraversalGroup
import androidx.compose.ui.semantics.onClick
import androidx.compose.ui.semantics.role
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.semantics.stateDescription
import androidx.compose.ui.semantics.traversalIndex
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import dev.synth.app.GameController
import dev.synth.app.TableBridge
import dev.synth.core.PendingRequest
import dev.synth.core.isLegalPlay
import dev.synth.core.spoken
import dev.synth.core.spokenCardState
import dev.synth.core.spokenTable
import kotlinx.coroutines.delay

// How long a new panel gets to settle before the screen reader is sent to it.
private const val READ_SETTLE_MS = 350L

/** A screen reader such as TalkBack is on, and fingers explore the screen rather than press it. */
internal val LocalReader = staticCompositionLocalOf { false }

@Composable
internal fun rememberReader(): Boolean {
    val context = LocalContext.current
    val manager = remember(context) { context.getSystemService(AccessibilityManager::class.java) }
    var on by remember { mutableStateOf(manager.isTouchExplorationEnabled) }
    DisposableEffect(manager) {
        val listener = AccessibilityManager.TouchExplorationStateChangeListener { on = it }
        manager.addTouchExplorationStateChangeListener(listener)
        on = manager.isTouchExplorationEnabled
        onDispose { manager.removeTouchExplorationStateChangeListener(listener) }
    }
    return on
}

/** Says nothing to a screen reader, which hears the same from somewhere else (Narrator, or a neighbour's words). */
internal fun Modifier.unread(): Modifier = semantics(mergeDescendants = true) { hideFromAccessibility() }

/** One stop for a screen reader, which reads [words] for whatever is drawn here, and nothing inside it. */
internal fun Modifier.readAs(words: String): Modifier = clearAndSetSemantics { contentDescription = words }

/** A drawing or a glyph on a button that has words of its own: read as well, it would only repeat them. */
internal fun Modifier.wordless(): Modifier = clearAndSetSemantics {}

/** Out of a screen reader's reach while a panel is open over it. */
@Composable
internal fun Modifier.behind(covered: Boolean): Modifier = if (covered && LocalReader.current) clearAndSetSemantics {} else this

/** Where a screen reader starts when this shows, and again whenever [key] changes. */
@Composable
internal fun Modifier.readFirst(key: Any? = Unit): Modifier {
    if (!LocalReader.current) return this
    val focus = remember { FocusRequester() }
    LaunchedEffect(key) {
        delay(READ_SETTLE_MS)
        runCatching { focus.requestFocus() }
    }
    return focusRequester(focus).focusable()
}

/** For the button that opens a panel: a screen reader comes back to it once the panel isn't [open] any more. */
@Composable
internal fun Modifier.readAfter(open: Boolean): Modifier {
    if (!LocalReader.current) return this
    val focus = remember { FocusRequester() }
    var opened by remember { mutableStateOf(false) }
    LaunchedEffect(open) {
        if (open) {
            opened = true
        } else if (opened) {
            opened = false
            delay(READ_SETTLE_MS)
            runCatching { focus.requestFocus() }
        }
    }
    return focusRequester(focus).focusable()
}

/**
 * The native table for a screen reader, which can't see into it: how the trick stands, and each card of the hand
 * as a button where it's drawn. These draw nothing and take no touches, so without a reader a finger still
 * reaches the table.
 */
@Composable
internal fun TableReader(controller: GameController, width: Dp, height: Dp, tableTop: Dp, tableBottom: Dp) {
    val model = controller.uiModel
    val hand = controller.handOrder
    val fan = remember(width, height, hand.size) { TableBridge.fan(width.value, height.value, hand.size) }
    Box(Modifier.fillMaxSize().semantics { isTraversalGroup = true }) {
        Box(
            Modifier
                .absoluteOffset(width / 4, tableTop)
                .size(width / 2, (tableBottom - tableTop).coerceAtLeast(48.dp))
                // Back to here once we've answered: what we answered with is gone.
                .readFirst(model.pendingRequest == null && controller.abandonedName == null)
                .testTag("table-reader")
                .semantics {
                    contentDescription = spokenTable(model)
                    traversalIndex = 0f
                },
        )
        hand.forEachIndexed { slot, card ->
            // By card, not by slot: the reader must not find itself on another card when one before it goes.
            key(card.id) {
                val playable = model.pendingRequest is PendingRequest.Play && isLegalPlay(model, card)
                Box(
                    Modifier
                        .absoluteOffset(fan[slot * 4].dp, fan[slot * 4 + 1].dp)
                        .size((fan[slot * 4 + 2] - fan[slot * 4]).dp, (fan[slot * 4 + 3] - fan[slot * 4 + 1]).dp)
                        .testTag("card-${card.id}")
                        .semantics {
                            contentDescription = card.spoken
                            spokenCardState(model, card)?.let { stateDescription = it }
                            role = Role.Button
                            traversalIndex = slot + 1f
                            if (playable) onClick("play") { controller.playCard(card); true } else disabled()
                        },
                )
            }
        }
    }
}
