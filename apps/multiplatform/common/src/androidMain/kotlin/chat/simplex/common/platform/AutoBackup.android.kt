package chat.simplex.common.platform

import android.content.Context
import android.content.Intent
import android.net.Uri
import android.provider.DocumentsContract
import androidx.activity.compose.rememberLauncherForActivityResult
import androidx.activity.result.contract.ActivityResultContracts
import androidx.compose.runtime.Composable
import androidx.work.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.views.database.AutoBackup
import chat.simplex.common.views.helpers.DBMigrationResult
import kotlinx.coroutines.delay
import java.io.File
import java.util.concurrent.TimeUnit

private const val AUTO_BACKUP_WORK_NAME = "AutoBackup"
private const val PERSISTABLE_FLAGS = Intent.FLAG_GRANT_READ_URI_PERMISSION or Intent.FLAG_GRANT_WRITE_URI_PERMISSION

actual fun scheduleAutoBackup() {
  val workManager = androidAppContext.getWorkManagerInstance()
  if (appPrefs.autoBackupEnabled.get() && appPrefs.autoBackupFolder.get() != null) {
    val constraints = Constraints.Builder()
      .setRequiresCharging(true)
      .setRequiresDeviceIdle(true)
      .build()
    val request = PeriodicWorkRequestBuilder<AutoBackupWorker>(1, TimeUnit.DAYS)
      .setConstraints(constraints)
      .build()
    workManager.enqueueUniquePeriodicWork(AUTO_BACKUP_WORK_NAME, ExistingPeriodicWorkPolicy.KEEP, request)
  } else {
    workManager.cancelUniqueWork(AUTO_BACKUP_WORK_NAME)
  }
}

actual fun saveAutoBackup(archive: File, folder: String): String {
  val resolver = androidAppContext.contentResolver
  val tree = Uri.parse(folder)
  val dir = DocumentsContract.buildDocumentUriUsingTree(tree, DocumentsContract.getTreeDocumentId(tree))
  val doc = DocumentsContract.createDocument(resolver, dir, "application/zip", archive.name)
    ?: throw Exception("cannot create ${archive.name}")
  try {
    val out = resolver.openOutputStream(doc, "w") ?: throw Exception("cannot write ${archive.name}")
    out.use { o -> archive.inputStream().use { it.copyTo(o) } }
  } catch (e: Exception) {
    runCatching { DocumentsContract.deleteDocument(resolver, doc) }
    throw e
  }
  return doc.toString()
}

actual fun deleteAutoBackup(location: String) {
  DocumentsContract.deleteDocument(androidAppContext.contentResolver, Uri.parse(location))
}

actual fun autoBackupFolderName(folder: String): String {
  val tree = Uri.parse(folder)
  return runCatching { DocumentsContract.getTreeDocumentId(tree) }.getOrNull() ?: folder
}

actual fun releaseAutoBackupFolder(folder: String) {
  runCatching { androidAppContext.contentResolver.releasePersistableUriPermission(Uri.parse(folder), PERSISTABLE_FLAGS) }
}

@Composable
actual fun rememberAutoBackupFolderPicker(onResult: (String?) -> Unit): () -> Unit {
  val launcher = rememberLauncherForActivityResult(ActivityResultContracts.OpenDocumentTree()) { uri ->
    if (uri != null) {
      try {
        androidAppContext.contentResolver.takePersistableUriPermission(uri, PERSISTABLE_FLAGS)
        onResult(uri.toString())
      } catch (e: SecurityException) {
        Log.e(TAG, "AutoBackup: no persistable permission for the folder: ${e.stackTraceToString()}")
        onResult(null)
      }
    } else {
      onResult(null)
    }
  }
  return { launcher.launch(null) }
}

class AutoBackupWorker(context: Context, params: WorkerParameters): CoroutineWorker(context, params) {
  override suspend fun doWork(): Result {
    // The process may have been started for this work: wait for the database and the chat to start
    var wait = 50_000
    while ((chatModel.chatDbStatus.value == null || chatModel.ctrlInitInProgress.value || chatModel.chatRunning.value == null) && wait > 0) {
      delay(100)
      wait -= 100
    }
    if (chatModel.chatDbStatus.value != DBMigrationResult.OK) {
      Log.d(TAG, "AutoBackup: database is not available")
      return Result.success()
    }
    AutoBackup.run(scheduled = true)
    return Result.success()
  }
}
