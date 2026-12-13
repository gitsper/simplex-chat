package chat.simplex.common.views.chat

import androidx.compose.foundation.*
import androidx.compose.foundation.gestures.scrollBy
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.lazy.grid.*
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.clip
import androidx.compose.ui.focus.focusProperties
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.painter.Painter
import androidx.compose.ui.input.key.*
import androidx.compose.ui.layout.onGloballyPositioned
import androidx.compose.ui.layout.positionInWindow
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.unit.*
import androidx.compose.ui.window.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.ui.theme.DEFAULT_PADDING_HALF
import chat.simplex.common.ui.theme.EmojiFont
import chat.simplex.common.views.helpers.KeyChangeEffect
import chat.simplex.common.views.helpers.SearchTextField
import chat.simplex.res.*
import dev.icerock.moko.resources.StringResource
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.launch

private const val EMOJI_DATA_RESOURCE = "/emoji/emoji.txt"
private const val EMOJI_GROUP_PREFIX = "@"
private val EMOJI_POPUP_WIDTH = 360.dp
private val EMOJI_POPUP_HEIGHT = 420.dp
private val EMOJI_CELL_SIZE = 38.dp
// fixed, so that arrow keys move by whole rows: 9 × 38 dp fit in the popup width less the grid padding
private const val EMOJI_GRID_COLUMNS = 9
private val EMOJI_SIZE = 26.dp
private val EMOJI_TAB_SIZE = 32.dp
private val EMOJI_TAB_ICON_SIZE = 20.dp
// the buttons left of the message field overlap by 8 dp, this keeps the emoji button a little apart
private val EMOJI_BUTTON_START_PADDING = 4.dp
private const val RECENT_EMOJIS_ICON = "🕘"
private const val LIGHT_SKIN_TONE = "\uD83C\uDFFB"

enum class EmojiCategory(val unicodeGroup: String, val icon: String, val title: StringResource) {
  Smileys("Smileys & Emotion", "😀", MR.strings.emoji_category_smileys),
  People("People & Body", "👋", MR.strings.emoji_category_people),
  Animals("Animals & Nature", "🐻", MR.strings.emoji_category_animals),
  Food("Food & Drink", "🍔", MR.strings.emoji_category_food),
  Travel("Travel & Places", "🚗", MR.strings.emoji_category_travel),
  Activities("Activities", "⚽", MR.strings.emoji_category_activities),
  Objects("Objects", "💡", MR.strings.emoji_category_objects),
  Symbols("Symbols", "🔣", MR.strings.emoji_category_symbols),
  Flags("Flags", "🏁", MR.strings.emoji_category_flags),
}

enum class SkinTone(val modifier: String) {
  Default(""),
  Light(LIGHT_SKIN_TONE),
  MediumLight("\uD83C\uDFFC"),
  Medium("\uD83C\uDFFD"),
  MediumDark("\uD83C\uDFFE"),
  Dark("\uD83C\uDFFF"),
}

// lightTone: the emoji with the light skin tone in every position that takes one, for emoji that have tone variants
data class EmojiData(val emoji: String, val name: String, val lightTone: String? = null) {
  fun withSkinTone(tone: SkinTone): String =
    if (lightTone == null || tone == SkinTone.Default) emoji else lightTone.replace(LIGHT_SKIN_TONE, tone.modifier)
}

private val SKIN_TONE_SAMPLE = EmojiData("✋", "raised hand", "✋$LIGHT_SKIN_TONE")

data class EmojiSection(val category: EmojiCategory, val emojis: List<EmojiData>)

fun parseEmojiData(lines: Sequence<String>): List<EmojiSection> {
  val sections = mutableListOf<EmojiSection>()
  var emojis = mutableListOf<EmojiData>()
  for (line in lines) {
    if (line.isEmpty()) continue
    if (line.startsWith(EMOJI_GROUP_PREFIX)) {
      val group = line.removePrefix(EMOJI_GROUP_PREFIX)
      val category = EmojiCategory.entries.firstOrNull { it.unicodeGroup == group }
        ?: throw IllegalArgumentException("unknown emoji group: $group")
      emojis = mutableListOf()
      sections.add(EmojiSection(category, emojis))
    } else {
      val fields = line.split("\t", limit = 3)
      emojis.add(EmojiData(fields[0], fields[1], fields.getOrNull(2)))
    }
  }
  return sections
}

val emojiSections: List<EmojiSection> by lazy {
  val stream = EmojiCategory::class.java.getResourceAsStream(EMOJI_DATA_RESOURCE)
    ?: throw IllegalStateException("missing resource $EMOJI_DATA_RESOURCE")
  stream.bufferedReader().useLines(::parseEmojiData)
}

fun searchEmoji(sections: List<EmojiSection>, query: String): List<EmojiData> {
  val q = query.trim()
  return sections.flatMap { s -> s.emojis.filter { it.name.contains(q, ignoreCase = true) } }
}

data class EmojiGridPosition(val section: Int, val index: Int)

enum class EmojiGridMove { Up, Down, Left, Right }

// Arrow key navigation of a grid of sections, each starting on a new row.
// null is the search field: Down and Right enter the grid, Up from the first row returns to search.
fun movedEmojiPosition(sectionSizes: List<Int>, columns: Int, from: EmojiGridPosition?, move: EmojiGridMove): EmojiGridPosition? {
  fun next(s: Int) = (s + 1 until sectionSizes.size).firstOrNull { sectionSizes[it] > 0 }
  fun prev(s: Int) = (s - 1 downTo 0).firstOrNull { sectionSizes[it] > 0 }
  if (from == null) {
    return when (move) {
      EmojiGridMove.Down, EmojiGridMove.Right -> next(-1)?.let { EmojiGridPosition(it, 0) }
      EmojiGridMove.Up, EmojiGridMove.Left -> null
    }
  }
  val (s, i) = from
  val size = sectionSizes[s]
  val column = i % columns
  return when (move) {
    EmojiGridMove.Right -> when {
      i + 1 < size -> EmojiGridPosition(s, i + 1)
      else -> next(s)?.let { EmojiGridPosition(it, 0) } ?: from
    }
    EmojiGridMove.Left -> when {
      i > 0 -> EmojiGridPosition(s, i - 1)
      else -> prev(s)?.let { EmojiGridPosition(it, sectionSizes[it] - 1) } ?: from
    }
    EmojiGridMove.Down -> when {
      i + columns < size -> EmojiGridPosition(s, i + columns)
      i / columns < (size - 1) / columns -> EmojiGridPosition(s, size - 1)
      else -> next(s)?.let { EmojiGridPosition(it, minOf(column, sectionSizes[it] - 1)) } ?: from
    }
    EmojiGridMove.Up -> when {
      i >= columns -> EmojiGridPosition(s, i - columns)
      else -> prev(s)?.let {
        val lastRowStart = (sectionSizes[it] - 1) / columns * columns
        EmojiGridPosition(it, minOf(lastRowStart + column, sectionSizes[it] - 1))
      }
    }
  }
}

// index of the emoji in the lazy grid, where each section has a header item when withHeaders
fun emojiGridItemIndex(sectionSizes: List<Int>, withHeaders: Boolean, position: EmojiGridPosition): Int {
  val header = if (withHeaders) 1 else 0
  return (0 until position.section).sumOf { sectionSizes[it] + header } + header + position.index
}

@Composable
actual fun ComposeEmojiButton(pickerShown: MutableState<Boolean>, enabled: Boolean, onEmoji: (String) -> Unit) {
  // the popup opens above the button, so in a short window it must not be taller than the space there
  var spaceAbove by remember { mutableStateOf(EMOJI_POPUP_HEIGHT) }
  val density = LocalDensity.current
  Box(Modifier.padding(start = EMOJI_BUTTON_START_PADDING).onGloballyPositioned { spaceAbove = with(density) { it.positionInWindow().y.toDp() } }) {
    EmojiIconButton(painterResource(MR.images.ic_add_reaction), stringResource(MR.strings.icon_descr_emoji), enabled) {
      pickerShown.value = !pickerShown.value
    }
    if (pickerShown.value) {
      Popup(
        popupPositionProvider = AboveAnchorPositionProvider,
        onDismissRequest = { pickerShown.value = false },
        properties = PopupProperties(focusable = true),
        // closing on KeyUp, as the window does, so that the same key release does not also close the top modal
        onKeyEvent = {
          if (it.key == Key.Escape) {
            if (it.type == KeyEventType.KeyUp) pickerShown.value = false
            true
          } else false
        }
      ) {
        EmojiPicker(height = minOf(EMOJI_POPUP_HEIGHT, spaceAbove), onEmoji = onEmoji)
      }
    }
  }
}

@Composable
actual fun ComposeEmojiPanel(pickerShown: MutableState<Boolean>, onEmoji: (String) -> Unit) {}

private object AboveAnchorPositionProvider : PopupPositionProvider {
  override fun calculatePosition(anchorBounds: IntRect, windowSize: IntSize, layoutDirection: LayoutDirection, popupContentSize: IntSize): IntOffset {
    val x = if (layoutDirection == LayoutDirection.Ltr) anchorBounds.left else anchorBounds.right - popupContentSize.width
    return IntOffset(
      x.coerceIn(0, maxOf(0, windowSize.width - popupContentSize.width)),
      (anchorBounds.top - popupContentSize.height).coerceAtLeast(0)
    )
  }
}

@Composable
private fun EmojiPicker(height: Dp, onEmoji: (String) -> Unit) {
  val sections = remember { emojiSections }
  // read once, so that the grid does not move under the pointer while several emoji are picked
  val recents = remember { recentEmojis().map { EmojiData(it, "") } }
  val skinTone = remember { derivedStateOf { SkinTone.entries.getOrElse(appPrefs.emojiSkinTone.state.value) { SkinTone.Default } } }
  val skinTonesShown = remember { mutableStateOf(false) }
  val query = remember { mutableStateOf("") }
  val found = remember { derivedStateOf { if (query.value.isBlank()) null else searchEmoji(sections, query.value) } }
  val gridSections = remember {
    derivedStateOf {
      // search results have no header, unless there are none
      found.value?.let { listOf(PickerSection(if (it.isEmpty()) MR.strings.no_emoji_found else null, "", it)) }
        ?: ((if (recents.isEmpty()) listOf() else listOf(PickerSection(MR.strings.emoji_category_recent, RECENT_EMOJIS_ICON, recents)))
            + sections.map { PickerSection(it.category.title, it.category.icon, it.emojis) })
    }
  }
  val sectionSizes = remember { derivedStateOf { gridSections.value.map { it.emojis.size } } }
  val selected = remember { mutableStateOf<EmojiGridPosition?>(null) }
  val gridState = rememberLazyGridState()
  KeyChangeEffect(found.value) {
    selected.value = null
    gridState.scrollToItem(0)
  }
  val headerIndexes = remember {
    derivedStateOf {
      var index = 0
      sectionSizes.value.map { size -> index.also { index += size + 1 } }
    }
  }
  fun pick(emoji: EmojiData) {
    val picked = emoji.withSkinTone(skinTone.value)
    recordRecentEmoji(picked)
    onEmoji(picked)
  }
  LaunchedEffect(selected.value) {
    val position = selected.value ?: return@LaunchedEffect
    val index = emojiGridItemIndex(sectionSizes.value, withHeaders = found.value == null, position)
    val layout = gridState.layoutInfo
    val item = layout.visibleItemsInfo.firstOrNull { it.index == index }
    when {
      item == null -> gridState.scrollToItem(index)
      item.offset.y < 0 -> gridState.scrollBy(item.offset.y.toFloat())
      item.offset.y + item.size.height > layout.viewportSize.height -> gridState.scrollBy((item.offset.y + item.size.height - layout.viewportSize.height).toFloat())
    }
  }
  // focus stays in the search field: arrows move the selection in the grid, Enter picks it, or the first search result
  fun onKey(event: KeyEvent): Boolean {
    if (event.type != KeyEventType.KeyDown || event.isShiftPressed || event.isCtrlPressed || event.isAltPressed || event.isMetaPressed) return false
    val move = when (event.key) {
      Key.DirectionDown -> EmojiGridMove.Down
      Key.DirectionUp -> EmojiGridMove.Up
      // without a selection left and right move the cursor in the search field
      Key.DirectionLeft -> if (selected.value != null) EmojiGridMove.Left else return false
      Key.DirectionRight -> if (selected.value != null) EmojiGridMove.Right else return false
      Key.Enter, Key.NumPadEnter -> {
        val position = selected.value ?: if (found.value.isNullOrEmpty()) return false else EmojiGridPosition(0, 0)
        pick(gridSections.value[position.section].emojis[position.index])
        return true
      }
      else -> return false
    }
    selected.value = movedEmojiPosition(sectionSizes.value, EMOJI_GRID_COLUMNS, selected.value, move)
    return true
  }
  Surface(
    Modifier.size(EMOJI_POPUP_WIDTH, height).onPreviewKeyEvent(::onKey),
    shape = RoundedCornerShape(12.dp),
    elevation = 8.dp,
    border = BorderStroke(1.dp, MaterialTheme.colors.secondary.copy(alpha = 0.2f))
  ) {
    Column {
      Row(verticalAlignment = Alignment.CenterVertically) {
        Icon(
          painterResource(MR.images.ic_search),
          contentDescription = null,
          Modifier.padding(start = DEFAULT_PADDING_HALF, end = DEFAULT_PADDING_HALF).size(22.dp),
          tint = MaterialTheme.colors.secondary
        )
        SearchTextField(Modifier.weight(1f), alwaysVisible = false) { query.value = it }
        EmojiTab(selected = skinTonesShown.value, onClick = { skinTonesShown.value = !skinTonesShown.value }, modifier = Modifier.padding(end = 6.dp)) {
          EmojiText(SKIN_TONE_SAMPLE.withSkinTone(skinTone.value), EMOJI_TAB_ICON_SIZE, stringResource(MR.strings.emoji_skin_tone))
        }
      }
      if (skinTonesShown.value) {
        SkinToneTabs(skinTone.value) {
          appPrefs.emojiSkinTone.set(it.ordinal)
          skinTonesShown.value = false
        }
      } else if (found.value == null) {
        EmojiCategoryTabs(gridSections.value.map { it.icon }, headerIndexes.value, gridState)
      }
      Divider()
      LazyVerticalGrid(
        columns = GridCells.Fixed(EMOJI_GRID_COLUMNS),
        state = gridState,
        modifier = Modifier.fillMaxSize(),
        contentPadding = PaddingValues(6.dp)
      ) {
        val tone = skinTone.value
        val selectedPosition = selected.value
        gridSections.value.forEachIndexed { s, section ->
          if (section.title != null) sectionHeader(section.title)
          itemsIndexed(section.emojis) { i, emoji ->
            EmojiCell(emoji.withSkinTone(tone), selected = selectedPosition == EmojiGridPosition(s, i)) { pick(emoji) }
          }
        }
      }
    }
  }
}

// recently used emoji are kept as picked, with their skin tone, so they have no tone variants
private class PickerSection(val title: StringResource?, val icon: String, val emojis: List<EmojiData>)

@Composable
private fun EmojiCategoryTabs(icons: List<String>, headerIndexes: List<Int>, gridState: LazyGridState) {
  val scope = rememberCoroutineScope()
  val selected = remember(headerIndexes) {
    derivedStateOf { headerIndexes.indexOfLast { it <= gridState.firstVisibleItemIndex } }
  }
  Row(Modifier.fillMaxWidth().padding(horizontal = 6.dp), horizontalArrangement = Arrangement.SpaceBetween) {
    icons.forEachIndexed { i, icon ->
      EmojiTab(selected = selected.value == i, onClick = { scope.launch { gridState.scrollToItem(headerIndexes[i]) } }) {
        EmojiText(icon, EMOJI_TAB_ICON_SIZE)
      }
    }
  }
}

@Composable
private fun SkinToneTabs(current: SkinTone, onTone: (SkinTone) -> Unit) {
  Row(Modifier.fillMaxWidth().padding(horizontal = 6.dp), horizontalArrangement = Arrangement.SpaceEvenly) {
    SkinTone.entries.forEach { tone ->
      EmojiTab(selected = tone == current, onClick = { onTone(tone) }) {
        EmojiText(SKIN_TONE_SAMPLE.withSkinTone(tone), EMOJI_TAB_ICON_SIZE)
      }
    }
  }
}

@Composable
private fun EmojiText(emoji: String, size: Dp, contentDescription: String? = null) {
  Text(
    emoji,
    if (contentDescription != null) Modifier.semantics { this.contentDescription = contentDescription } else Modifier,
    fontFamily = EmojiFont,
    fontSize = with(LocalDensity.current) { size.toSp() },
    maxLines = 1
  )
}

@Composable
private fun EmojiTab(selected: Boolean, onClick: () -> Unit, modifier: Modifier = Modifier, content: @Composable () -> Unit) {
  Box(
    modifier
      .size(EMOJI_TAB_SIZE)
      .clip(RoundedCornerShape(8.dp))
      .background(if (selected) MaterialTheme.colors.secondary.copy(alpha = 0.15f) else Color.Transparent)
      .focusProperties { canFocus = false }
      .clickable(onClick = onClick),
    contentAlignment = Alignment.Center
  ) {
    content()
  }
}

private fun LazyGridScope.sectionHeader(title: StringResource) {
  item(span = { GridItemSpan(maxLineSpan) }) {
    Text(
      stringResource(title),
      Modifier.padding(start = 4.dp, top = 8.dp, bottom = 4.dp),
      style = MaterialTheme.typography.body2,
      color = MaterialTheme.colors.secondary
    )
  }
}

@Composable
private fun EmojiCell(emoji: String, selected: Boolean, onClick: () -> Unit) {
  Box(
    Modifier
      .size(EMOJI_CELL_SIZE)
      .clip(RoundedCornerShape(8.dp))
      .background(if (selected) MaterialTheme.colors.secondary.copy(alpha = 0.15f) else Color.Transparent)
      // not focusable, so that the search field keeps focus and typing after a click goes to search
      .focusProperties { canFocus = false }
      .clickable(onClick = onClick),
    contentAlignment = Alignment.Center
  ) {
    EmojiText(emoji, EMOJI_SIZE)
  }
}

@Composable
private fun EmojiIconButton(icon: Painter, contentDescription: String, enabled: Boolean, onClick: () -> Unit) {
  IconButton(onClick, enabled = enabled) {
    Icon(
      icon,
      contentDescription = contentDescription,
      tint = if (enabled) MaterialTheme.colors.primary else MaterialTheme.colors.secondary,
      modifier = Modifier
        .size(28.dp)
        .clip(CircleShape)
    )
  }
}
