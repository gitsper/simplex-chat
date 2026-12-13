package chat.simplex.common.platform

import androidx.compose.runtime.Composable
import androidx.compose.runtime.remember
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.database.AutoBackup
import chat.simplex.common.views.helpers.withBGApi
import kotlinx.coroutines.*
import java.io.File
import java.nio.file.Files
import java.nio.file.StandardCopyOption

private const val AUTO_BACKUP_CHECK_INTERVAL_MS = 60 * 60 * 1000L
private var autoBackupJob: Job? = null

actual fun scheduleAutoBackup() {
  if (appPrefs.autoBackupEnabled.get() && appPrefs.autoBackupFolder.get() != null) {
    if (autoBackupJob?.isActive == true) return
    autoBackupJob = CoroutineScope(Dispatchers.Default).launch {
      while (isActive) {
        delay(AUTO_BACKUP_CHECK_INTERVAL_MS)
        AutoBackup.run(scheduled = true)
      }
    }
  } else {
    autoBackupJob?.cancel()
    autoBackupJob = null
  }
}

actual fun saveAutoBackup(archive: File, folder: String): String {
  val dir = File(folder)
  if (!dir.isDirectory) throw Exception("folder not found: $folder")
  val target = File(dir, archive.name)
  val part = File(dir, archive.name + ".part")
  try {
    Files.copy(archive.toPath(), part.toPath(), StandardCopyOption.REPLACE_EXISTING)
    Files.move(part.toPath(), target.toPath(), StandardCopyOption.ATOMIC_MOVE)
  } catch (e: Exception) {
    part.delete()
    throw e
  }
  return target.absolutePath
}

actual fun deleteAutoBackup(location: String) {
  File(location).delete()
}

actual fun autoBackupFolderName(folder: String): String = folder

actual fun releaseAutoBackupFolder(folder: String) {}

@Composable
actual fun rememberAutoBackupFolderPicker(onResult: (String?) -> Unit): () -> Unit = remember {
  {
    withBGApi {
      // without a file name the save dialog chooses a directory
      val dir = simplexWindowState.saveDialog.awaitResult()
      onResult(dir?.takeIf { it.isDirectory }?.absolutePath)
    }
  }
}
