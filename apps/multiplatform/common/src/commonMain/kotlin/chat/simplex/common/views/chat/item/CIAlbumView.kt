package chat.simplex.common.views.chat.item

import androidx.compose.foundation.*
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.clipToBounds
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.layout.ContentScale
import androidx.compose.ui.layout.layoutId
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.*
import chat.simplex.common.views.chat.*
import chat.simplex.common.views.helpers.*
import chat.simplex.res.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.withContext

/** Images and videos sent together (one album id), drawn as one grid in the bubble of the album's caption item. */
class AlbumContext(
  /** The album's items in the order they were sent; the caption is on the last one. */
  val items: List<ChatItem>,
  /** Opens the full screen gallery at the given item. */
  val provider: (Long) -> (() -> ImageGalleryProvider),
  /** The menu of one photo or video of the album (reply to it, save, forward or delete only it). */
  val tileMenu: (@Composable (ChatItem, MutableState<Boolean>) -> Unit)? = null,
) {
  val ids: List<Long> get() = items.map { it.id }

  fun withTileMenu(tileMenu: @Composable (ChatItem, MutableState<Boolean>) -> Unit) = AlbumContext(items, provider, tileMenu)
}

val LocalAlbum = compositionLocalOf<AlbumContext?> { null }

/** The album that [ci] is drawn as, when it is the item showing an album of 2 or more items. */
@Composable
fun albumOf(ci: ChatItem): AlbumContext? =
  LocalAlbum.current?.takeIf { album -> album.items.size > 1 && album.items.any { it.id == ci.id } }

/** How many tiles each row has: rows of 3, with rows of 2 first when the count isn't a multiple of 3. */
fun albumRows(count: Int): List<Int> {
  if (count <= 0) return emptyList()
  if (count == 1) return listOf(1)
  val rows = (count + 2) / 3
  val twos = rows * 3 - count
  return List(rows) { i -> if (i < twos) 2 else 3 }
}

private val ALBUM_GAP = 2.dp

@Composable
fun CIAlbumView(album: AlbumContext, receiveFile: (Long) -> Unit) {
  val width = albumWidth()
  val rows = remember(album.items.size) { albumRows(album.items.size) }
  Column(
    Modifier.layoutId(CHAT_IMAGE_LAYOUT_ID).width(width),
    verticalArrangement = Arrangement.spacedBy(ALBUM_GAP)
  ) {
    var start = 0
    for (count in rows) {
      val rowItems = album.items.subList(start, start + count)
      start += count
      val tileSize = (width - ALBUM_GAP * (count - 1)) / count
      Row(Modifier.fillMaxWidth().height(tileSize), horizontalArrangement = Arrangement.spacedBy(ALBUM_GAP)) {
        for (item in rowItems) {
          key(item.id) {
            Box(Modifier.weight(1f).fillMaxHeight()) {
              AlbumTile(item, album, receiveFile)
            }
          }
        }
      }
    }
  }
}

@Composable
private fun albumWidth(): Dp = minOf(chat.simplex.common.ui.theme.DEFAULT_MAX_IMAGE_WIDTH, imageViewFullWidth())

@Composable
private fun AlbumTile(item: ChatItem, album: AlbumContext, receiveFile: (Long) -> Unit) {
  val mc = item.content.msgContent
  val file = item.file
  val previewImage = when (mc) {
    is MsgContent.MCImage -> mc.image
    is MsgContent.MCVideo -> mc.image
    else -> return
  }
  val showMenu = remember { mutableStateOf(false) }
  val blurred = remember { mutableStateOf(appPrefs.privacyMediaBlurRadius.get() > 0) }
  val preview = remember(previewImage) { base64ToBitmap(previewImage) }
  val loaded = remember { mutableStateOf<ImageBitmap?>(null) }
  val hidden = blurHidesMedia(true, blurred)
  if (mc is MsgContent.MCImage && !hidden && file?.loaded == true) {
    LaunchedEffect(file.fileId, file.fileStatus) {
      loaded.value = withContext(Dispatchers.IO) { getLoadedImage(file)?.first }
    }
  }
  val openMenu = { showMenu.value = true }
  Box(
    Modifier
      .fillMaxSize()
      .desktopModifyBlurredState(blurred, showMenu)
      .clipToBounds()
  ) {
    Image(
      loaded.value ?: preview,
      contentDescription = stringResource(if (mc is MsgContent.MCVideo) MR.strings.video_descr else MR.strings.image_descr),
      modifier = Modifier
        .fillMaxSize()
        .combinedClickable(onLongClick = openMenu, onClick = { onTileClick(item, album, receiveFile) })
        .onRightClick(openMenu)
        .privacyBlur(false, preview, blurred, chatViewScrollState.collectAsState(), onLongClick = openMenu),
      contentScale = ContentScale.Crop
    )
    if (mc is MsgContent.MCVideo && !hidden) {
      Surface(
        Modifier.align(Alignment.Center),
        color = Color.Black.copy(alpha = 0.25f),
        shape = RoundedCornerShape(percent = 50),
      ) {
        Icon(painterResource(MR.images.ic_play_arrow_filled), null, Modifier.padding(6.dp).size(24.dp), tint = Color.White)
      }
      Text(
        durationText(mc.duration),
        Modifier
          .align(Alignment.BottomStart)
          .padding(4.dp)
          .background(Color.Black.copy(alpha = 0.35f), RoundedCornerShape(percent = 50))
          .padding(horizontal = 5.dp, vertical = 1.dp),
        color = Color.White,
        fontSize = 11.sp
      )
    }
    if (file != null && !hidden) {
      Box(Modifier.align(Alignment.TopEnd).padding(5.dp)) {
        AlbumTileStatus(file)
      }
    } else if (file == null && !hidden && canAskOtherDevices(null, item.id)) {
      // E9h8d: an item without a record of its file: a tap asks the other devices for it
      Box(Modifier.align(Alignment.TopEnd).padding(5.dp)) {
        AlbumTileAskIcon()
      }
    }
    // E9h8d: the line of the other devices ("Getting from <device>…", H3), as a single image shows it
    if (!hidden) DeviceFileLineOverlay(item.id, file)
    album.tileMenu?.invoke(item, showMenu)
  }
}

private fun onTileClick(item: ChatItem, album: AlbumContext, receiveFile: (Long) -> Unit) {
  // E9h8d: an item without a record of its file (the copy and the history pages of earlier builds): the other devices
  // are asked for it, as a single image is (E9h8c)
  val file = item.file ?: run { if (canAskOtherDevices(null, item.id)) askOtherDevices(item.id); return }
  val video = item.content.msgContent is MsgContent.MCVideo
  when (val status = file.fileStatus) {
    is CIFileStatus.RcvInvitation, is CIFileStatus.RcvAborted ->
      if (file.fileProhibited != null) showProhibitedFileAlert(file, file.fileProhibited) else receiveFile(file.fileId)
    is CIFileStatus.RcvAccepted ->
      when (file.fileProtocol) {
        FileProtocol.XFTP -> AlertManager.shared.showAlertMsg(
          generalGetString(if (video) MR.strings.waiting_for_video else MR.strings.waiting_for_image),
          generalGetString(if (video) MR.strings.video_will_be_received_when_contact_completes_uploading else MR.strings.image_will_be_received_when_contact_completes_uploading)
        )
        FileProtocol.SMP -> AlertManager.shared.showAlertMsg(
          generalGetString(if (video) MR.strings.waiting_for_video else MR.strings.waiting_for_image),
          generalGetString(if (video) MR.strings.video_will_be_received_when_contact_is_online else MR.strings.image_will_be_received_when_contact_is_online)
        )
        FileProtocol.LOCAL -> {}
      }
    // E9h8d: the file servers no longer have the file: the other devices are asked for it, as a single image does
    is CIFileStatus.RcvError -> if (canAskOtherDevices(file, item.id)) askOtherDevices(item.id) else showFileErrorAlert(status.rcvFileError, file)
    is CIFileStatus.RcvWarning -> showFileErrorAlert(status.rcvFileError, temporary = true)
    is CIFileStatus.SndError -> showFileErrorAlert(status.sndFileError)
    is CIFileStatus.SndWarning -> showFileErrorAlert(status.sndFileError, temporary = true)
    // E9h8d: an item that the user sent from another device (E9h8b): the other devices are asked for it
    is CIFileStatus.Invalid -> if (fileOnOtherDevice(file)) receiveFile(file.fileId)
    else ->
      if (file.loaded) {
        val provider = album.provider(item.id)
        ModalManager.fullscreen.showCustomModal(animated = false) { close ->
          ImageFullScreenView(provider, close)
        }
      }
  }
}

@Composable
private fun AlbumTileStatus(file: CIFile) {
  @Composable
  fun icon(icon: dev.icerock.moko.resources.ImageResource) {
    Box(Modifier.size(22.dp).background(Color.Black.copy(alpha = 0.35f), RoundedCornerShape(percent = 50)), contentAlignment = Alignment.Center) {
      Icon(painterResource(icon), stringResource(MR.strings.icon_descr_file), Modifier.size(16.dp), tint = Color.White)
    }
  }
  @Composable
  fun progress() {
    Box(Modifier.size(22.dp).background(Color.Black.copy(alpha = 0.35f), RoundedCornerShape(percent = 50)), contentAlignment = Alignment.Center) {
      CircularProgressIndicator(Modifier.size(14.dp), color = Color.White, strokeWidth = 2.dp)
    }
  }
  when (file.fileStatus) {
    is CIFileStatus.SndStored -> if (file.fileProtocol == FileProtocol.XFTP) progress()
    is CIFileStatus.SndTransfer -> progress()
    is CIFileStatus.SndCancelled, is CIFileStatus.SndError -> icon(MR.images.ic_close)
    is CIFileStatus.SndWarning, is CIFileStatus.RcvWarning -> icon(MR.images.ic_warning_filled)
    is CIFileStatus.RcvInvitation -> icon(if (file.expired && fileSizeValid(file)) MR.images.ic_close else MR.images.ic_arrow_downward)
    is CIFileStatus.RcvAccepted -> icon(MR.images.ic_more_horiz)
    is CIFileStatus.RcvTransfer -> progress()
    is CIFileStatus.RcvAborted -> icon(MR.images.ic_sync_problem)
    is CIFileStatus.RcvCancelled, is CIFileStatus.RcvError -> icon(MR.images.ic_close)
    // E9h8d: the download arrow for an item that the user sent from another device (E9h8b)
    is CIFileStatus.Invalid -> icon(if (fileOnOtherDevice(file)) MR.images.ic_arrow_downward else MR.images.ic_question_mark)
    is CIFileStatus.SndComplete, is CIFileStatus.RcvComplete -> {}
  }
}

// E9h8d: the download arrow of an item without a record of its file, drawn as [AlbumTileStatus] draws its icons
@Composable
private fun AlbumTileAskIcon() {
  Box(Modifier.size(22.dp).background(Color.Black.copy(alpha = 0.35f), RoundedCornerShape(percent = 50)), contentAlignment = Alignment.Center) {
    Icon(painterResource(MR.images.ic_arrow_downward), stringResource(MR.strings.icon_descr_asked_to_receive), Modifier.size(16.dp), tint = Color.White)
  }
}

/** The menu of one photo or video of an album: reply to it, save or download it, forward or delete only it. */
@Composable
fun AlbumTileMenu(
  rhId: Long?,
  cInfo: ChatInfo,
  item: ChatItem,
  showMenu: MutableState<Boolean>,
  composeState: MutableState<ComposeState>,
  useLinkPreviews: Boolean,
  live: Boolean,
  preview: Boolean,
  fullDeleteAllowed: Boolean,
  deleteMessage: (Long, CIDeleteMode) -> Unit,
  forwardItem: (ChatInfo, ChatItem) -> Unit,
  cancelFile: (Long) -> Unit,
) {
  val saveFileLauncher = rememberSaveFileLauncher(ciFile = item.file)
  DefaultDropdownMenu(showMenu) {
    val file = item.file
    if (item.meta.itemDeleted == null && !live && !item.localNote && cInfo.sendMsgEnabled) {
      ItemAction(stringResource(MR.strings.reply_verb), painterResource(MR.images.ic_reply), onClick = {
        composeState.value = if (composeState.value.editing) {
          ComposeState(contextItem = ComposeContextItem.QuotedItem(item), useLinkPreviews = useLinkPreviews)
        } else {
          composeState.value.copy(contextItem = ComposeContextItem.QuotedItem(item))
        }
        showMenu.value = false
      })
    }
    val cachedRemoteReqs = remember { CIFile.cachedRemoteFileRequests }
    if (file != null && (getLoadedFilePath(file) != null || (chatModel.connectedToRemote() && cachedRemoteReqs[file.fileSource] != false && file.loaded))) {
      SaveContentItemAction(item, saveFileLauncher, showMenu)
    } else if (file != null && file.fileStatus is CIFileStatus.RcvInvitation && fileSizeValid(file)) {
      ItemAction(stringResource(MR.strings.download_file), painterResource(MR.images.ic_arrow_downward), onClick = {
        withBGApi {
          val user = chatModel.currentUser.value
          if (user != null) chatModel.controller.receiveFile(rhId, user, file.fileId)
        }
        showMenu.value = false
      })
    }
    if (file?.forwardingAllowed() == true && !live) {
      ItemAction(stringResource(MR.strings.forward_chat_item), painterResource(MR.images.ic_forward), onClick = {
        forwardItem(cInfo, item)
        showMenu.value = false
      })
    }
    val cancelAction = file?.cancelAction
    if (file != null && cancelAction != null && !item.localNote) {
      CancelFileItemAction(file.fileId, showMenu, cancelFile = cancelFile, cancelAction = cancelAction)
    }
    if (!preview) {
      ItemAction(stringResource(MR.strings.delete_verb), painterResource(MR.images.ic_delete), onClick = {
        showMenu.value = false
        val questionText = if (!item.chatDir.sent || fullDeleteAllowed || cInfo is ChatInfo.Local) {
          generalGetString(MR.strings.delete_message_cannot_be_undone_warning)
        } else {
          generalGetString(MR.strings.delete_message_mark_deleted_warning)
        }
        deleteMessageAlertDialog(item, questionText, cInfo, deleteMessage = deleteMessage)
      }, color = Color.Red)
    }
  }
}

/** Deletes all items of an album, for me or (when all of them can be) for everybody. */
@Composable
fun DeleteAlbumAction(
  cInfo: ChatInfo,
  items: List<ChatItem>,
  showMenu: MutableState<Boolean>,
  deleteMessage: (Long, CIDeleteMode) -> Unit,
  deleteMessages: (List<Long>) -> Unit,
) {
  ItemAction(stringResource(MR.strings.delete_all), painterResource(MR.images.ic_delete), onClick = {
    showMenu.value = false
    val forAll = items.all { it.meta.deletable && !it.localNote && !it.isReport }
    deleteMessagesAlertDialog(
      items.map { it.id },
      generalGetString(MR.strings.delete_messages_cannot_be_undone_warning),
      forAll = forAll,
      editorial = publicGroupEditor(cInfo),
      deleteMessages = { ids, forEverybody ->
        if (forEverybody) ids.forEach { deleteMessage(it, CIDeleteMode.cidmBroadcast) } else deleteMessages(ids)
      }
    )
  }, color = Color.Red)
}

@Composable
fun AlbumSaveAndDownloadActions(rhId: Long?, items: List<ChatItem>, showMenu: MutableState<Boolean>) {
  val saveable = items.filter { getLoadedFilePath(it.file) != null }
  val downloadable = items.filter { val f = it.file; f != null && f.fileStatus is CIFileStatus.RcvInvitation && fileSizeValid(f) }
  if (saveable.isNotEmpty()) {
    SaveAllAlbumAction(saveable, showMenu)
  }
  if (downloadable.isNotEmpty()) {
    ItemAction(stringResource(MR.strings.download_all), painterResource(MR.images.ic_arrow_downward), onClick = {
      withBGApi {
        val user = chatModel.currentUser.value
        if (user != null) downloadable.forEach { ci -> ci.file?.let { chatModel.controller.receiveFile(rhId, user, it.fileId) } }
      }
      showMenu.value = false
    })
  }
}

/** Writes the loaded file of [ciFile] to [to], decrypting it when it is stored encrypted. */
fun writeLoadedFile(ciFile: CIFile, to: java.io.OutputStream): Boolean {
  val filePath = getLoadedFilePath(ciFile) ?: return false
  return try {
    val args = ciFile.fileSource?.cryptoArgs
    if (args != null) {
      createTmpFileAndDelete { tmpFile ->
        decryptCryptoFile(filePath, args, tmpFile.absolutePath)
        tmpFile.inputStream().use { it.copyTo(to) }
      }
    } else {
      java.io.File(filePath).inputStream().use { it.copyTo(to) }
    }
    true
  } catch (e: Exception) {
    Log.e(TAG, "writeLoadedFile: ${e.stackTraceToString()}")
    false
  }
}
