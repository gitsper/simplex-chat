package chat.simplex.common.views.chat

import SectionBottomSpacer
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.*
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.lazy.LazyListState
import androidx.compose.foundation.lazy.items
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.clipToBounds
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.layout.ContentScale
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.chat.item.*
import chat.simplex.common.views.chatlist.openChat
import chat.simplex.common.views.helpers.*
import chat.simplex.res.*
import dev.icerock.moko.resources.ImageResource
import dev.icerock.moko.resources.StringResource
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.sync.Mutex
import kotlinx.coroutines.sync.withLock
import kotlinx.coroutines.withContext
import kotlinx.datetime.Instant
import kotlinx.datetime.TimeZone
import kotlinx.datetime.toLocalDateTime
import java.time.YearMonth
import java.time.format.DateTimeFormatter

const val CHAT_MEDIA_PAGE_SIZE = 60
private const val CHAT_MEDIA_MIN_TILE_DP = 110f
private const val CHAT_MEDIA_MIN_COLUMNS = 3

enum class ChatMediaTab(
  val contentTags: List<MsgContentTag>,
  val title: StringResource,
  val emptyText: StringResource,
  val icon: ImageResource
) {
  Media(listOf(MsgContentTag.Image, MsgContentTag.Video), MR.strings.chat_media_tab_media, MR.strings.chat_media_no_media, MR.images.ic_image),
  Files(listOf(MsgContentTag.File), MR.strings.content_filter_files, MR.strings.chat_media_no_files, MR.images.ic_draft),
  Links(listOf(MsgContentTag.Link), MR.strings.content_filter_links, MR.strings.chat_media_no_links, MR.images.ic_link),
  Voice(listOf(MsgContentTag.Voice), MR.strings.chat_media_tab_voice, MR.strings.chat_media_no_voice, MR.images.ic_mic)
}

// The order the core pages a chat in: item_ts in groups, created_at in direct chats and notes, then the item ID.
data class ContentItemKey(val ts: Instant, val itemId: Long): Comparable<ContentItemKey> {
  override fun compareTo(other: ContentItemKey): Int = compareValuesBy(this, other, { it.ts }, { it.itemId })
}

fun contentItemKey(chatType: ChatType, ci: ChatItem): ContentItemKey =
  ContentItemKey(if (chatType == ChatType.Group) ci.meta.itemTs else ci.meta.createdAt, ci.id)

// The items of one content type loaded so far, newest first.
data class ContentPages(val items: List<ChatItem> = emptyList(), val hasMore: Boolean = true) {
  fun withPage(chatType: ChatType, page: List<ChatItem>, requested: Int): ContentPages {
    val loadedIds = items.map { it.id }.toSet()
    val added = page.filter { it.id !in loadedIds }
    return ContentPages(
      (items + added).sortedByDescending { contentItemKey(chatType, it) },
      hasMore = page.size >= requested
    )
  }
}

// The core filters by one content type per request, so a tab with several types (images and videos) merges their pages.
// An item is held back while a type with more to load could still have items newer than it: the shown order never changes.
fun mergedContentItems(chatType: ChatType, pages: List<ContentPages>): List<ChatItem> {
  if (pages.any { it.hasMore && it.items.isEmpty() }) return emptyList()
  val loadedDownTo = pages.filter { it.hasMore }.maxOfOrNull { contentItemKey(chatType, it.items.last()) }
  return pages
    .flatMap { it.items }
    .filter { loadedDownTo == null || contentItemKey(chatType, it) >= loadedDownTo }
    .sortedByDescending { contentItemKey(chatType, it) }
}

// The type that holds back the others, to load next; null when everything is loaded.
fun nextPagesToLoad(chatType: ChatType, pages: List<ContentPages>): Int? {
  val notStarted = pages.indexOfFirst { it.hasMore && it.items.isEmpty() }
  if (notStarted != -1) return notStarted
  return pages.indices
    .filter { pages[it].hasMore }
    .maxByOrNull { contentItemKey(chatType, pages[it].items.last()) }
}

fun shownContentItems(tab: ChatMediaTab, items: List<ChatItem>): List<ChatItem> =
  items.filter { ci ->
    val mc = ci.content.msgContent
    ci.meta.itemDeleted == null && when (tab) {
      ChatMediaTab.Media -> mc is MsgContent.MCImage || mc is MsgContent.MCVideo
      ChatMediaTab.Files -> ci.file != null
      ChatMediaTab.Links -> true
      ChatMediaTab.Voice -> mc is MsgContent.MCVoice
    }
  }

data class ContentMonth(val year: Int, val month: Int, val items: List<ChatItem>)

// items are newest first, so the items of one month are next to each other
fun groupContentByMonth(chatType: ChatType, items: List<ChatItem>, tz: TimeZone): List<ContentMonth> {
  val months = mutableListOf<ContentMonth>()
  for (ci in items) {
    val t = contentItemKey(chatType, ci).ts.toLocalDateTime(tz)
    val last = months.lastOrNull()
    if (last != null && last.year == t.year && last.month == t.monthNumber) {
      months[months.lastIndex] = last.copy(items = last.items + ci)
    } else {
      months.add(ContentMonth(t.year, t.monthNumber, listOf(ci)))
    }
  }
  return months
}

fun contentMonthTitle(month: ContentMonth): String =
  YearMonth.of(month.year, month.month).format(DateTimeFormatter.ofPattern("LLLL yyyy"))

fun chatMediaGridColumns(widthDp: Float): Int =
  maxOf(CHAT_MEDIA_MIN_COLUMNS, (widthDp / CHAT_MEDIA_MIN_TILE_DP).toInt())

class ChatMediaLoader(
  private val chatType: ChatType,
  private val contentTags: List<MsgContentTag>,
  private val pageSize: Int = CHAT_MEDIA_PAGE_SIZE,
  private val loadPage: suspend (MsgContentTag, ChatPagination) -> List<ChatItem>?
) {
  private var pages = contentTags.map { ContentPages() }
  private val mutex = Mutex()
  val items = mutableStateOf<List<ChatItem>>(emptyList())
  val canLoadMore = mutableStateOf(true)

  // Loads pages until more items can be shown or everything is loaded.
  suspend fun loadMore() = mutex.withLock {
    val shown = items.value.size
    while (true) {
      val i = nextPagesToLoad(chatType, pages) ?: break
      val oldest = pages[i].items.lastOrNull()
      val pagination = if (oldest == null) ChatPagination.Last(pageSize) else ChatPagination.Before(oldest.id, pageSize)
      val page = loadPage(contentTags[i], pagination)
      if (page == null) {
        canLoadMore.value = false
        return@withLock
      }
      pages = pages.mapIndexed { j, p -> if (j == i) p.withPage(chatType, page, pageSize) else p }
      val merged = mergedContentItems(chatType, pages)
      items.value = merged
      if (merged.size > shown) break
    }
    canLoadMore.value = nextPagesToLoad(chatType, pages) != null
  }
}

fun showChatMediaView(rhId: Long?, chatInfo: ChatInfo, closeOtherModals: Boolean) {
  if (closeOtherModals) ModalManager.end.closeModals()
  ModalManager.end.showCustomModal { close ->
    ChatMediaView(rhId, chatInfo, close)
  }
}

@Composable
fun ChatMediaView(rhId: Long?, chatInfo: ChatInfo, close: () -> Unit) {
  KeyChangeEffect(chatModel.chatId.value) {
    ModalManager.end.closeModals()
  }
  ModalView(close) {
    ChatMediaLayout(rhId, chatInfo.chatType, chatInfo.apiId)
  }
}

@Composable
private fun BoxScope.ChatMediaLayout(rhId: Long?, chatType: ChatType, apiId: Long) {
  val selectedTab = remember { mutableStateOf(ChatMediaTab.Media) }
  val loaders = remember(rhId, chatType, apiId) {
    ChatMediaTab.entries.associateWith { tab ->
      ChatMediaLoader(chatType, tab.contentTags) { tag, pagination ->
        chatModel.controller.apiGetChat(rhId, chatType, apiId, scope = null, contentTag = tag, pagination = pagination)?.first?.chatItems
      }
    }
  }
  ChatMediaContent(chatType, loaders, selectedTab, showInChat = { ci -> showContentItemInChat(rhId, chatType, apiId, ci.id) })
}

@Composable
private fun BoxScope.ChatMediaContent(
  chatType: ChatType,
  loaders: Map<ChatMediaTab, ChatMediaLoader>,
  selectedTab: MutableState<ChatMediaTab>,
  showInChat: (ChatItem) -> Unit
) {
  val listStates = remember { ChatMediaTab.entries.associateWith { LazyListState() } }
  val tab = selectedTab.value
  val loader = loaders.getValue(tab)
  val listState = listStates.getValue(tab)
  val loaded = loader.items.value
  val canLoadMore = loader.canLoadMore.value
  val shownItems = remember(tab, loaded) { shownContentItems(tab, loaded) }
  val oneHandUI = remember { appPrefs.oneHandUI.state }
  val view = LocalMultiplatformView()
  val openMedia: (ChatItem) -> Unit = { ci ->
    if (ci.file?.loaded == true && (getLoadedFilePath(ci.file) != null || chatModel.connectedToRemote())) {
      hideKeyboard(view)
      val provider = { providerForGallery(shownItems.asReversed(), ci.id) {} }
      ModalManager.fullscreen.showCustomModal(animated = false) { close ->
        ImageFullScreenView(provider, close)
      }
    } else {
      showInChat(ci)
    }
  }

  BoxWithConstraints(Modifier.fillMaxSize()) {
    val columns = chatMediaGridColumns(maxWidth.value)
    val tileSize = maxWidth / columns
    val months = remember(tab, shownItems) {
      if (tab == ChatMediaTab.Media) groupContentByMonth(chatType, shownItems, TimeZone.currentSystemDefault()) else emptyList()
    }
    val scrolling = remember(listState) { derivedStateOf { listState.isScrollInProgress } }
    LazyColumnWithScrollBar(
      state = listState,
      contentPadding = PaddingValues(
        top = if (oneHandUI.value) WindowInsets.statusBars.asPaddingValues().calculateTopPadding() + DEFAULT_PADDING + 5.dp else topPaddingToContent(false)
      )
    ) {
      item(key = "title") {
        AppBarTitle(stringResource(MR.strings.chat_media_page))
      }
      if (shownItems.isEmpty() && !canLoadMore) {
        item(key = "empty") {
          Box(Modifier.fillMaxWidth().padding(DEFAULT_PADDING), contentAlignment = Alignment.Center) {
            Text(stringResource(tab.emptyText), color = MaterialTheme.colors.secondary, textAlign = TextAlign.Center)
          }
        }
      }
      if (tab == ChatMediaTab.Media) {
        months.forEach { month ->
          item(key = "month ${month.year} ${month.month}") {
            Text(
              contentMonthTitle(month),
              Modifier.padding(horizontal = DEFAULT_PADDING, vertical = DEFAULT_PADDING_HALF),
              color = MaterialTheme.colors.secondary,
              fontSize = 14.sp
            )
          }
          items(month.items.chunked(columns), key = { row -> "row ${row.first().id}" }) { row ->
            Row(Modifier.fillMaxWidth()) {
              row.forEach { ci ->
                ChatMediaTile(ci, tileSize, scrolling, open = { openMedia(ci) }, showInChat = { showInChat(ci) })
              }
            }
          }
        }
      } else {
        items(shownItems, key = { ci -> "item ${ci.id}" }) { ci ->
          ChatContentRow(tab, ci, showInChat = { showInChat(ci) })
          Divider()
        }
      }
      if (canLoadMore) {
        // the key changes with every loaded page: while this item stays on the screen, the next page is loaded
        item(key = "more ${loaded.size}") {
          LaunchedEffect(Unit) {
            loader.loadMore()
          }
          Box(Modifier.fillMaxWidth().padding(DEFAULT_PADDING), contentAlignment = Alignment.Center) {
            CircularProgressIndicator(Modifier.size(24.dp), color = MaterialTheme.colors.secondary, strokeWidth = 2.dp)
          }
        }
      }
      item(key = "bottom") {
        SectionBottomSpacer()
        SectionBottomSpacer()
      }
    }
  }
  Box(Modifier.align(Alignment.BottomCenter).navigationBarsPadding().offset(x = 0.dp, y = if (oneHandUI.value) -AppBarHeight * fontSizeSqrtMultiplier else 0.dp)) {
    TabRow(
      selectedTabIndex = tab.ordinal,
      Modifier.height(AppBarHeight * fontSizeSqrtMultiplier),
      backgroundColor = MaterialTheme.colors.background,
      contentColor = MaterialTheme.colors.primary,
    ) {
      ChatMediaTab.entries.forEach { t ->
        Tab(
          selected = tab == t,
          onClick = { selectedTab.value = t },
          text = { Text(stringResource(t.title), fontSize = 13.sp, maxLines = 1, overflow = TextOverflow.Ellipsis) },
          selectedContentColor = MaterialTheme.colors.primary,
          unselectedContentColor = MaterialTheme.colors.secondary,
        )
      }
    }
    Divider()
  }
}

@Composable
private fun ChatMediaTile(ci: ChatItem, size: Dp, scrolling: State<Boolean>, open: () -> Unit, showInChat: () -> Unit) {
  val mc = ci.content.msgContent
  val preview = when (mc) {
    is MsgContent.MCImage -> mc.image
    is MsgContent.MCVideo -> mc.image
    else -> ""
  }
  val bitmap = remember(preview) { base64ToBitmap(preview) }
  val showMenu = remember { mutableStateOf(false) }
  val blurred = remember { mutableStateOf(appPrefs.privacyMediaBlurRadius.get() > 0) }
  Box(
    Modifier.size(size).padding(1.dp).clipToBounds().desktopModifyBlurredState(blurred, showMenu),
    contentAlignment = Alignment.Center
  ) {
    Image(
      bitmap,
      contentDescription = stringResource(if (mc is MsgContent.MCVideo) MR.strings.video_descr else MR.strings.image_descr),
      modifier = Modifier
        .fillMaxSize()
        .combinedClickable(
          onLongClick = { showMenu.value = true },
          onClick = open
        )
        .onRightClick { showMenu.value = true }
        .privacyBlur(false, bitmap, blurred, scrollState = scrolling, onLongClick = { showMenu.value = true }),
      contentScale = ContentScale.Crop
    )
    if (ci.file?.loaded != true) {
      Icon(painterResource(MR.images.ic_arrow_downward), null, Modifier.size(24.dp), tint = Color.White)
    } else if (mc is MsgContent.MCVideo) {
      Icon(painterResource(MR.images.ic_play_arrow_filled), null, Modifier.size(28.dp), tint = Color.White)
    }
    if (mc is MsgContent.MCVideo) {
      Text(
        durationText(mc.duration),
        Modifier.align(Alignment.BottomEnd).padding(4.dp),
        color = Color.White,
        fontSize = 11.sp
      )
    }
    DefaultDropdownMenu(showMenu) {
      ItemAction(stringResource(MR.strings.chat_media_show_in_chat), painterResource(MR.images.ic_chat_bubble), onClick = {
        showMenu.value = false
        showInChat()
      })
    }
  }
}

@Composable
private fun ChatContentRow(tab: ChatMediaTab, ci: ChatItem, showInChat: () -> Unit) {
  val mc = ci.content.msgContent
  val title = when (tab) {
    ChatMediaTab.Files -> ci.file?.fileName ?: ci.text
    ChatMediaTab.Links -> (mc as? MsgContent.MCLink)?.preview?.title?.takeIf { it.isNotBlank() } ?: ci.text
    ChatMediaTab.Voice -> if (mc is MsgContent.MCVoice) durationText(mc.duration) else ci.text
    ChatMediaTab.Media -> ci.text
  }
  val file = ci.file
  val details = listOfNotNull(
    ci.memberDisplayName,
    if (tab == ChatMediaTab.Files && file != null) formatBytes(file.fileSize) else null,
    if (tab == ChatMediaTab.Links && mc is MsgContent.MCLink) mc.preview.uri else null,
    localDate(ci.meta.itemTs)
  ).joinToString(" · ")
  Row(
    Modifier
      .fillMaxWidth()
      .clickable(onClick = showInChat)
      .padding(horizontal = DEFAULT_PADDING, vertical = DEFAULT_PADDING_HALF),
    verticalAlignment = Alignment.CenterVertically
  ) {
    Icon(painterResource(tab.icon), null, Modifier.size(24.dp), tint = MaterialTheme.colors.secondary)
    Spacer(Modifier.width(DEFAULT_PADDING))
    Column(Modifier.weight(1f)) {
      Text(title, maxLines = 2, overflow = TextOverflow.Ellipsis)
      Text(details, maxLines = 1, overflow = TextOverflow.Ellipsis, color = MaterialTheme.colors.secondary, fontSize = 13.sp)
    }
  }
}

private const val PREVIEW_MEDIA_IMAGE = "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAACgAAAAeCAIAAADRv8uKAAAAK0lEQVR42u3NMQ0AAAgDsElDB5oQjQw4mvRvavpExGKxWCwWi8VisVj8N16BwmJsLEkbxwAAAABJRU5ErkJggg=="

private fun previewContentItem(id: Long, daysAgo: Int, content: MsgContent, fileName: String, fileSize: Long = 100, fileStatus: CIFileStatus = CIFileStatus.RcvComplete): ChatItem =
  ChatItem(
    chatDir = CIDirection.DirectRcv(),
    meta = CIMeta.getSample(id, Instant.fromEpochSeconds(previewDate.epochSeconds - daysAgo * 86400L), text = content.text),
    content = CIContent.RcvMsgContent(content),
    reactions = emptyList(),
    file = CIFile.getSample(fileId = id, fileName = fileName, fileSize = fileSize, filePath = null, fileStatus = fileStatus)
  )

@Composable
private fun ChatMediaPreview(tab: ChatMediaTab, items: List<ChatItem>) {
  val loaders = remember {
    ChatMediaTab.entries.associateWith { t ->
      ChatMediaLoader(ChatType.Direct, t.contentTags) { tag, _ ->
        if (t == tab && tag == t.contentTags.first()) items else emptyList()
      }.also { runBlocking { it.loadMore() } }
    }
  }
  SimpleXTheme {
    Box(Modifier.fillMaxSize()) {
      ChatMediaContent(ChatType.Direct, loaders, remember { mutableStateOf(tab) }, showInChat = {})
    }
  }
}

@Preview
@Composable
fun PreviewChatMediaGrid() {
  ChatMediaPreview(ChatMediaTab.Media, listOf(
    previewContentItem(7, 0, MsgContent.MCImage("", PREVIEW_MEDIA_IMAGE), "image7.jpg"),
    previewContentItem(6, 1, MsgContent.MCVideo("", PREVIEW_MEDIA_IMAGE, 75), "video6.mp4"),
    previewContentItem(5, 2, MsgContent.MCImage("", PREVIEW_MEDIA_IMAGE), "image5.jpg", fileStatus = CIFileStatus.RcvInvitation),
    previewContentItem(4, 3, MsgContent.MCImage("", PREVIEW_MEDIA_IMAGE), "image4.jpg"),
    previewContentItem(3, 20, MsgContent.MCImage("", PREVIEW_MEDIA_IMAGE), "image3.jpg"),
    previewContentItem(2, 21, MsgContent.MCVideo("", PREVIEW_MEDIA_IMAGE, 3725), "video2.mp4"),
  ))
}

@Preview
@Composable
fun PreviewChatMediaFiles() {
  ChatMediaPreview(ChatMediaTab.Files, listOf(
    previewContentItem(3, 0, MsgContent.MCFile(""), "report.pdf", fileSize = 2_500_000),
    previewContentItem(2, 2, MsgContent.MCFile(""), "a file with a very long name that does not fit in one line of the list, version 2 (final).tar.gz", fileSize = 1024),
    previewContentItem(1, 40, MsgContent.MCFile("notes"), "notes.txt", fileSize = 12),
  ))
}

private fun showContentItemInChat(rhId: Long?, chatType: ChatType, apiId: Long, itemId: Long) {
  withBGApi {
    openChat(secondaryChatsCtx = null, rhId, chatType, apiId, openAroundItemId = itemId)
    withContext(Dispatchers.Main) {
      // the item is not in the chat when it could not be loaded (it was deleted): the page stays open
      if (chatModel.chatsContext.chatItems.value.any { it.id == itemId }) {
        ModalManager.end.closeModals()
      }
    }
  }
}
