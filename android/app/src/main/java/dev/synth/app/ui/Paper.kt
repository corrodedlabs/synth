package dev.synth.app.ui

import androidx.compose.animation.core.Animatable
import androidx.compose.animation.core.FastOutSlowInEasing
import androidx.compose.animation.core.tween
import androidx.compose.foundation.background
import androidx.compose.foundation.border
import androidx.compose.foundation.clickable
import androidx.compose.foundation.interaction.MutableInteractionSource
import androidx.compose.foundation.interaction.collectIsPressedAsState
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.BoxScope
import androidx.compose.foundation.layout.BoxWithConstraints
import androidx.compose.foundation.layout.BoxWithConstraintsScope
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.ColumnScope
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.defaultMinSize
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.foundation.text.BasicText
import androidx.compose.runtime.Composable
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.getValue
import androidx.compose.runtime.remember
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.alpha
import androidx.compose.ui.draw.drawBehind
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.graphics.Brush
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.CompositingStrategy
import androidx.compose.ui.graphics.nativeCanvas
import androidx.compose.ui.graphics.toArgb
import androidx.compose.ui.graphics.Shape
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.input.pointer.pointerInput
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.semantics.Role
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.selected
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.text.ExperimentalTextApi
import androidx.compose.ui.text.TextStyle
import androidx.compose.ui.text.font.Font
import androidx.compose.ui.text.font.FontFamily
import androidx.compose.ui.text.font.FontStyle
import androidx.compose.ui.text.font.FontVariation
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.text.rememberTextMeasurer
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import dev.synth.app.R
import dev.synth.core.tableNameParts

// The web overlay's palette and shapes (app/index.html), kept as one small kit so no screen reaches for Material.
internal val Ink = Color(0xFF3B2F2A)
internal val Red = Color(0xFFA33C2E)
internal val Indigo = Color(0xFF2F5878)
internal val Green = Color(0xFF2F6035)
internal val PassBrown = Color(0xFF765C35)
internal val PaperLight = Color(0xFFFDFAF3)
internal val PaperMid = Color(0xFFF7F1E7)
internal val PaperDark = Color(0xFFEFE5D8)
internal val Gold = Color(0xFF856832)
internal val PressTint = Ink.copy(alpha = 0.07f)

@OptIn(ExperimentalTextApi::class)
internal val Cormorant = FontFamily(
    Font(R.font.cormorant_garamond, FontWeight.W400, variationSettings = FontVariation.Settings(FontVariation.weight(400))),
    Font(R.font.cormorant_garamond, FontWeight.W500, variationSettings = FontVariation.Settings(FontVariation.weight(500))),
    Font(R.font.cormorant_garamond, FontWeight.W600, variationSettings = FontVariation.Settings(FontVariation.weight(600))),
)

internal fun serif(
    size: Int,
    weight: FontWeight = FontWeight.W400,
    color: Color = Ink,
    spacing: Float = 0.4f,
    italic: Boolean = false,
    align: TextAlign = TextAlign.Center,
) = TextStyle(
    fontFamily = Cormorant,
    fontSize = size.sp,
    fontWeight = weight,
    color = color,
    letterSpacing = spacing.sp,
    fontStyle = if (italic) FontStyle.Italic else FontStyle.Normal,
    fontFeatureSettings = "lnum",
    textAlign = align,
)

internal fun sans(
    size: Int,
    weight: FontWeight = FontWeight.W500,
    color: Color = Ink,
    spacing: Float = 0.2f,
    align: TextAlign = TextAlign.Center,
) = TextStyle(
    fontFamily = FontFamily.SansSerif,
    fontSize = size.sp,
    fontWeight = weight,
    color = color,
    letterSpacing = spacing.sp,
    fontFeatureSettings = "tnum",
    textAlign = align,
)

// Arabic, Hindi, Malayalam and their neighbours join their letters, and letter spacing would pull them apart.
private val JOINED = Regex("[\u0590-\u109F\u1780-\u1CFF\uA8E0-\uA8FF\uFB50-\uFEFF]")
private fun spaced(text: String, spacing: Float): Float = if (JOINED.containsMatchIn(text)) 0f else spacing

/** [size], or as much smaller as [text] needs to fit on one line of [room], but never below [least]. */
@Composable
internal fun sizeToFit(text: String, room: Dp, size: Int, least: Int, weight: FontWeight = FontWeight.W400, spacing: Float = 0.4f): Int {
    val measurer = rememberTextMeasurer()
    val density = LocalDensity.current
    return remember(text, room, size, least, weight, spacing, density) {
        val most = with(density) { room.toPx() }
        (size downTo least + 1).firstOrNull {
            measurer.measure(text, serif(it, weight, spacing = spaced(text, spacing)), softWrap = false, density = density).size.width <= most
        } ?: least
    }
}

/** A player's initial, made smaller when it is a wide one, such as ക്ഷ, so it stays inside its [ring]. */
@Composable
internal fun Initial(text: String, ring: Dp, size: Int, color: Color, modifier: Modifier = Modifier) {
    val fitted = sizeToFit(text, ring * 0.62f, size, least = 1, weight = FontWeight.W600, spacing = 0f)
    Txt(text, modifier, size = fitted, weight = FontWeight.W600, color = color, spacing = 0f)
}

/** A player's name: smaller when it is a long one, and on a second line where it is too long even then. */
@Composable
internal fun NameTxt(name: String, size: Int, least: Int) {
    BoxWithConstraints { Txt(name, size = sizeToFit(name, sizeNow().width, size, least), maxLines = 2) }
}

/** A table's name on one line, made smaller first. A long one then loses the end of its player's name, never its number. */
@Composable
internal fun TableName(room: String, size: Int, least: Int, modifier: Modifier = Modifier, weight: FontWeight = FontWeight.W400, color: Color = Ink) {
    val (player, number) = tableNameParts(room)
    BoxWithConstraints(modifier.readAs(room)) {
        val fitted = sizeToFit(room, sizeNow().width, size, least, weight)
        Row {
            Txt(player, Modifier.weight(1f, fill = false).alignByBaseline(), size = fitted, weight = weight, color = color, maxLines = 1)
            Txt(number, Modifier.alignByBaseline(), size = fitted, weight = weight, color = color, maxLines = 1)
        }
    }
}

@Composable
internal fun SansTxt(
    text: String,
    modifier: Modifier = Modifier,
    size: Int = 13,
    weight: FontWeight = FontWeight.W500,
    color: Color = Ink,
    opacity: Float = 1f,
    spacing: Float = 0.2f,
    align: TextAlign = TextAlign.Center,
    maxLines: Int = Int.MAX_VALUE,
) {
    BasicText(
        text = text,
        modifier = modifier,
        style = sans(size, weight, color.copy(alpha = color.alpha * opacity), spaced(text, spacing), align),
        maxLines = maxLines,
        overflow = if (maxLines == Int.MAX_VALUE) TextOverflow.Clip else TextOverflow.Ellipsis,
    )
}

@Composable
internal fun Txt(
    text: String,
    modifier: Modifier = Modifier,
    size: Int = 18,
    weight: FontWeight = FontWeight.W400,
    color: Color = Ink,
    opacity: Float = 1f,
    spacing: Float = 0.4f,
    italic: Boolean = false,
    align: TextAlign = TextAlign.Center,
    maxLines: Int = Int.MAX_VALUE,
) {
    BasicText(
        text = text,
        modifier = modifier,
        style = serif(size, weight, color.copy(alpha = color.alpha * opacity), spaced(text, spacing), italic, align),
        maxLines = maxLines,
        overflow = if (maxLines == Int.MAX_VALUE) TextOverflow.Clip else TextOverflow.Ellipsis,
    )
}

/**
 * maxWidth and maxHeight by the density as it is now. When the phone's display size changes, the scope's own stay
 * a step behind, which left the seats' rings away from their cards.
 */
@Composable
internal fun BoxWithConstraintsScope.sizeNow(): DpSize =
    with(LocalDensity.current) { DpSize(constraints.maxWidth.toDp(), constraints.maxHeight.toDp()) }

/** A panel or paper screen owns its touches. Everything else is left for the table underneath. */
internal fun Modifier.takesTouches(): Modifier = pointerInput(Unit) {
    awaitPointerEventScope { while (true) awaitPointerEvent() }
}

/** The body background: warm paper, lighter around the upper middle. */
internal fun Modifier.paperBackground(): Modifier = drawBehind {
    val radius = maxOf(size.width, size.height) * 0.75f
    drawRect(
        Brush.radialGradient(
            0f to PaperLight,
            0.6f to PaperMid,
            1f to PaperDark,
            center = Offset(size.width / 2, size.height * 0.3f),
            radius = radius,
        ),
    )
}

private val ENTRANCE = tween<Float>(320, easing = FastOutSlowInEasing)

/** Banners and panels settle in gently; a modifier only, so it never affects touches. */
@Composable
internal fun Modifier.entrance(entering: Boolean = true, compositing: CompositingStrategy = CompositingStrategy.Auto): Modifier {
    val reduce = LocalReduceMotion.current
    val progress = remember { Animatable(if (entering && !reduce) 0f else 1f) }
    LaunchedEffect(Unit) { progress.animateTo(1f, ENTRANCE) }
    return graphicsLayer {
        alpha = progress.value
        val scale = 0.94f + 0.06f * progress.value
        scaleX = scale
        scaleY = scale
        compositingStrategy = compositing
    }
}

/** A few views in one pill, the active one raised. [tabs] holds each one's name and test tag. */
@Composable
internal fun SegmentedTabs(tabs: List<Pair<String, String>>, active: Int, size: Int, horizontal: Dp, onSelect: (Int) -> Unit) {
    val pill = RoundedCornerShape(999.dp)
    Row(
        Modifier.background(Ink.copy(alpha = 0.08f), pill).border(1.dp, Ink.copy(alpha = 0.14f), pill).padding(3.dp),
        horizontalArrangement = Arrangement.spacedBy(2.dp),
    ) {
        tabs.forEachIndexed { index, (label, tag) ->
            val shows = index == active
            Box(
                Modifier
                    .testTag(tag)
                    .semantics { selected = shows }
                    .background(if (shows) PaperLight else Color.Transparent, pill)
                    .then(if (shows) Modifier.border(1.dp, Ink.copy(alpha = 0.16f), pill) else Modifier)
                    .clickable(role = Role.Tab) { if (!shows) onSelect(index) }
                    .padding(horizontal = horizontal, vertical = 5.dp),
                contentAlignment = Alignment.Center,
            ) {
                Txt(
                    label,
                    size = size,
                    weight = if (shows) FontWeight.W600 else FontWeight.W500,
                    color = if (shows) Red else Ink,
                    opacity = if (shows) 1f else 0.65f,
                )
            }
        }
    }
}

private val PANEL_CORNER = 6.dp
private val PanelShape = RoundedCornerShape(PANEL_CORNER)
private val PANEL_SHADOW_BLUR = 26.dp  // a CSS blur of 30px, in Android's measure
private val PANEL_SHADOW_DROP = 10.dp
private val PANEL_SHADOW = Color(0xFF3B2F2A).copy(alpha = 0.12f)

/**
 * `.panel`: translucent paper, a hairline border, a soft shadow. The shadow is painted with the paper rather
 * than left to an elevation, which Android drops from a layer while its alpha animates. Alpha is applied to
 * each draw instead of through an offscreen buffer, which would clip the shadow to the panel while it fades.
 */
@Composable
internal fun Panel(
    modifier: Modifier = Modifier,
    fill: Color = PaperLight.copy(alpha = 0.96f),
    borderColor: Color = Ink.copy(alpha = 0.18f),
    padding: Dp = 16.dp,
    entering: Boolean = false,
    content: @Composable ColumnScope.() -> Unit,
) {
    Column(
        modifier
            .entrance(entering, CompositingStrategy.ModulateAlpha)
            .drawBehind {
                val corner = PANEL_CORNER.toPx()
                val paint = android.graphics.Paint(android.graphics.Paint.ANTI_ALIAS_FLAG).apply {
                    color = fill.toArgb()
                    setShadowLayer(PANEL_SHADOW_BLUR.toPx(), 0f, PANEL_SHADOW_DROP.toPx(), PANEL_SHADOW.toArgb())
                }
                drawContext.canvas.nativeCanvas.drawRoundRect(0f, 0f, size.width, size.height, corner, corner, paint)
            }
            .border(1.dp, borderColor, PanelShape)
            .takesTouches()
            .padding(padding),
        horizontalAlignment = Alignment.CenterHorizontally,
        content = content,
    )
}

/** The shared press behaviour: no ripple, only the web's soft ink tint. */
@Composable
internal fun Pressable(
    onClick: () -> Unit,
    modifier: Modifier = Modifier,
    enabled: Boolean = true,
    shape: Shape = RoundedCornerShape(4.dp),
    fill: Color = Color.Transparent,
    border: Color = Ink.copy(alpha = 0.45f),
    contentAlignment: Alignment = Alignment.Center,
    content: @Composable BoxScope.() -> Unit,
) {
    val source = remember { MutableInteractionSource() }
    val pressed by source.collectIsPressedAsState()
    Box(
        modifier
            .alpha(if (enabled) 1f else 0.35f)
            .background(fill, shape)
            .background(if (pressed) PressTint else Color.Transparent, shape)
            .border(1.dp, border, shape)
            .clickable(source, indication = null, enabled = enabled, role = Role.Button, onClick = onClick),
        contentAlignment = contentAlignment,
        content = content,
    )
}

/** `.panel button` */
@Composable
internal fun PaperButton(
    text: String,
    onClick: () -> Unit,
    modifier: Modifier = Modifier,
    enabled: Boolean = true,
    size: Int = 18,
    color: Color = Ink,
    fill: Color = Color.Transparent,
    spacing: Float = 0.4f,
    horizontal: Dp = 16.dp,
    spoken: String? = null,  // for a screen reader, when [text] itself keeps changing
) {
    val border = if (color == Ink) Ink.copy(alpha = 0.45f) else color.copy(alpha = 0.45f)
    val named = if (spoken != null) modifier.semantics { contentDescription = spoken } else modifier
    Pressable(onClick, named.defaultMinSize(minHeight = 44.dp), enabled, fill = fill, border = border) {
        Txt(text, (if (spoken != null) Modifier.wordless() else Modifier).padding(horizontal = horizontal, vertical = 6.dp), size = size, color = color, spacing = spacing)
    }
}

/** The quiet underlined actions: standings, share invite, back. */
@Composable
internal fun LinkButton(text: String, onClick: () -> Unit, modifier: Modifier = Modifier, size: Int = 16) {
    val source = remember { MutableInteractionSource() }
    val pressed by source.collectIsPressedAsState()
    Box(
        modifier
            .defaultMinSize(minHeight = 44.dp)
            .clickable(source, indication = null, role = Role.Button, onClick = onClick)
            .padding(horizontal = 8.dp),
        contentAlignment = Alignment.Center,
    ) {
        Txt(
            text,
            Modifier.drawBehind {
                drawLine(
                    Ink.copy(alpha = 0.35f),
                    Offset(0f, this.size.height),
                    Offset(this.size.width, this.size.height),
                    strokeWidth = 1.dp.toPx(),
                )
            },
            size = size,
            opacity = if (pressed) 1f else 0.65f,
            spacing = 0.8f,
        )
    }
}

/** `#sound-button, #leave-match`: the corner chips. */
@Composable
internal fun Chip(
    text: String,
    onClick: () -> Unit,
    modifier: Modifier = Modifier,
    color: Color = Ink,
    armed: Boolean = false,
    size: Int = 15,
) {
    Pressable(
        onClick,
        modifier.defaultMinSize(minWidth = 40.dp, minHeight = 40.dp),
        shape = RoundedCornerShape(999.dp),
        fill = PaperLight.copy(alpha = 0.72f),
        border = if (armed) color.copy(alpha = 0.6f) else Ink.copy(alpha = 0.3f),
    ) {
        Txt(text, Modifier.padding(horizontal = 12.dp), size = size, color = color, opacity = if (armed) 1f else 0.8f, spacing = 0.8f, maxLines = 1)
    }
}

/** A short centred stack with the web's breathing room. */
@Composable
internal fun Stack(modifier: Modifier = Modifier, gap: Dp = 8.dp, content: @Composable ColumnScope.() -> Unit) {
    Column(modifier, Arrangement.spacedBy(gap), Alignment.CenterHorizontally, content)
}
