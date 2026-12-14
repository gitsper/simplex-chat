package chat.simplex.common.views.database

import SectionBottomSpacer
import SectionTextFooter
import SectionView
import androidx.compose.foundation.layout.*
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Modifier
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.ChatModel.controller
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.usersettings.*
import chat.simplex.res.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.*
import kotlinx.coroutines.sync.Mutex
import kotlinx.datetime.Clock
import java.io.File
import kotlin.time.Duration.Companion.hours

object AutoBackup {
  private val minInterval = 20.hours
  private val mutex = Mutex()
  val inProgress = mutableStateOf(false)

  // The archive is only as safe as the database passphrase, and an archive encrypted with the random passphrase can't be restored.
  fun passphraseAllowsBackup(): Boolean =
    !appPrefs.initialRandomDBPassphrase.state.value && chatModel.chatDbEncrypted.value != false

  fun setFolder(folder: String) {
    val old = appPrefs.autoBackupFolder.get()
    if (old != null && old != folder) {
      releaseAutoBackupFolder(old)
      // the previous backup stays in the old folder: it is not deleted by the next backup in the new one
      appPrefs.autoBackupLastFile.set(null)
    }
    appPrefs.autoBackupFolder.set(folder)
  }

  fun setEnabled(enabled: Boolean) {
    appPrefs.autoBackupEnabled.set(enabled)
    scheduleAutoBackup()
  }

  /** Returns true when a backup was saved. [scheduled] runs are skipped when not due or when the app is in use. */
  suspend fun run(scheduled: Boolean): Boolean = withContext(NonCancellable) {
    if (!mutex.tryLock()) return@withContext false
    try {
      runLocked(scheduled)
    } finally {
      mutex.unlock()
    }
  }

  private suspend fun runLocked(scheduled: Boolean): Boolean {
    val m = chatModel
    val folder = appPrefs.autoBackupFolder.get()
    if (!appPrefs.autoBackupEnabled.get() || folder == null) return false
    if (scheduled) {
      val lastAttempt = appPrefs.autoBackupLastAttempt.get()
      if (lastAttempt != null && Clock.System.now() - lastAttempt < minInterval) return false
      if (isAppVisibleAndFocused()) return false
    }
    if (!passphraseAllowsBackup()) {
      appPrefs.autoBackupLastError.set(generalGetString(MR.strings.auto_backup_set_passphrase))
      return false
    }
    val user = m.currentUser.value
    if (
      user == null || m.chatRunning.value != true || m.chatDbChanged.value || m.migrationState.value != null || m.activeCall.value != null
      || m.remoteCtrlSession.value != null || m.remoteHosts.any { it.sessionState is RemoteHostSessionState.Connected }
    ) {
      Log.d(TAG, "AutoBackup: skipped, chat is not ready")
      return false
    }
    appPrefs.autoBackupLastAttempt.set(Clock.System.now())
    inProgress.value = true
    var archive: File? = null
    try {
      // Not stopChatAsync: it persists chatStopped, and the chat would stay stopped if the process died during the backup.
      // Not platform.androidChatStopped: a foreground service can't be started again from the background.
      controller.apiStopChat()
      m.chatRunning.value = false
      val exported = try {
        // Encrypted databases and media don't compress, compression only makes the pause longer
        exportChatArchive(m, databaseExportDir, mutableStateOf(null), disableCompression = true)
      } finally {
        restartChat(user)
      }
      archive = File(exported.first)
      val saved = saveAutoBackup(archive, folder)
      val previous = appPrefs.autoBackupLastFile.get()
      appPrefs.autoBackupLastFile.set(saved)
      appPrefs.autoBackupLastTime.set(Clock.System.now())
      appPrefs.autoBackupLastError.set(
        if (m.chatRunning.value != true) generalGetString(MR.strings.auto_backup_chat_not_restarted)
        else if (exported.second.isNotEmpty()) String.format(generalGetString(MR.strings.auto_backup_files_not_saved), exported.second.size)
        else null
      )
      if (previous != null && previous != saved) {
        try {
          deleteAutoBackup(previous)
        } catch (e: Exception) {
          Log.e(TAG, "AutoBackup: error deleting the previous backup: ${e.stackTraceToString()}")
        }
      }
      return true
    } catch (e: Throwable) {
      Log.e(TAG, "AutoBackup: ${e.stackTraceToString()}")
      appPrefs.autoBackupLastError.set(e.message ?: e.toString())
      return false
    } finally {
      archive?.delete()
      inProgress.value = false
    }
  }

  private suspend fun restartChat(user: User) {
    try {
      controller.startChat(user)
    } catch (e: Throwable) {
      Log.e(TAG, "AutoBackup: error starting chat: ${e.stackTraceToString()}")
      m.chatRunning.value = false
      ntfManager.showMessage(generalGetString(MR.strings.auto_backup_chat_not_restarted), e.message ?: e.toString())
    }
  }

  private val m get() = chatModel
}

@Composable
fun AutoBackupView() {
  val enabled = remember { appPrefs.autoBackupEnabled.state }
  val folder = remember { appPrefs.autoBackupFolder.state }
  val lastTime = remember { appPrefs.autoBackupLastTime.state }
  val lastError = remember { appPrefs.autoBackupLastError.state }
  val inProgress = remember { AutoBackup.inProgress }
  val allowed = AutoBackup.passphraseAllowsBackup()
  val enableAfterPick = remember { mutableStateOf(false) }
  val pickFolder = rememberAutoBackupFolderPicker { picked ->
    if (picked != null) {
      AutoBackup.setFolder(picked)
      if (enableAfterPick.value) AutoBackup.setEnabled(true)
    }
    enableAfterPick.value = false
  }
  ColumnWithScrollBar {
    AppBarTitle(stringResource(MR.strings.auto_backup))
    SectionView {
      PreferenceToggleWithIcon(
        stringResource(MR.strings.auto_backup_toggle),
        painterResource(MR.images.ic_backup),
        disabled = !allowed || inProgress.value,
        checked = enabled.value && allowed,
      ) { on ->
        if (!on) {
          AutoBackup.setEnabled(false)
        } else authenticateBackupChange {
          if (folder.value == null) {
            enableAfterPick.value = true
            pickFolder()
          } else {
            AutoBackup.setEnabled(true)
          }
        }
      }
      SettingsActionItemWithContent(
        painterResource(MR.images.ic_folder_open),
        stringResource(MR.strings.auto_backup_folder),
        click = { authenticateBackupChange(pickFolder) },
        disabled = !allowed || inProgress.value,
      ) {
        val f = folder.value
        Text(
          if (f == null) stringResource(MR.strings.auto_backup_folder_not_set) else autoBackupFolderName(f),
          maxLines = 1,
          color = MaterialTheme.colors.secondary
        )
      }
      SettingsActionItem(
        painterResource(MR.images.ic_ios_share),
        stringResource(MR.strings.auto_backup_now),
        click = { authenticateBackupChange { withLongRunningApi { AutoBackup.run(scheduled = false) } } },
        textColor = MaterialTheme.colors.primary,
        iconColor = MaterialTheme.colors.primary,
        disabled = !allowed || !enabled.value || folder.value == null || inProgress.value
      )
    }
    if (!allowed) {
      SectionTextFooter(stringResource(MR.strings.auto_backup_set_passphrase), color = WarningOrange)
      SectionView {
        SettingsActionItem(
          painterResource(MR.images.ic_lock),
          stringResource(MR.strings.database_passphrase),
          click = { ModalManager.start.showModal(cardScreen = true) { DatabaseEncryptionView(chatModel, false) } },
        )
      }
    } else {
      val time = lastTime.value
      SectionTextFooter(
        if (inProgress.value) stringResource(MR.strings.auto_backup_in_progress)
        else if (time != null) String.format(stringResource(MR.strings.auto_backup_last), localTimestamp(time))
        else stringResource(MR.strings.auto_backup_no_backups)
      )
      val err = lastError.value
      if (err != null) {
        SectionTextFooter(String.format(stringResource(MR.strings.auto_backup_last_error), err), color = WarningOrange)
      }
    }
    SectionTextFooter(stringResource(if (appPlatform.isAndroid) MR.strings.auto_backup_desc_android else MR.strings.auto_backup_desc_desktop))
    SectionTextFooter(stringResource(MR.strings.auto_backup_passphrase_desc))
    SectionBottomSpacer()
  }
}

// Same as manual export: choosing where the database goes requires app authentication.
private fun authenticateBackupChange(onSuccess: () -> Unit) {
  if (appPrefs.performLA.get()) {
    authenticate(
      generalGetString(MR.strings.auto_backup),
      generalGetString(MR.strings.auth_log_in_using_credential),
      oneTime = true,
      completed = { laResult ->
        when (laResult) {
          LAResult.Success, is LAResult.Unavailable -> onSuccess()
          is LAResult.Error -> laFailedAlert()
          is LAResult.Failed -> {}
        }
      }
    )
  } else {
    onSuccess()
  }
}
