package chat.simplex.common.platform

import androidx.compose.runtime.Composable
import java.io.File

/** Schedules the automatic backup when it is enabled and has a folder, cancels it otherwise. */
expect fun scheduleAutoBackup()

/** Copies [archive] into the backup [folder] under its own name and returns the location of the copy. */
expect fun saveAutoBackup(archive: File, folder: String): String

/** Deletes a backup previously returned by [saveAutoBackup]. */
expect fun deleteAutoBackup(location: String)

expect fun autoBackupFolderName(folder: String): String

/** Gives up the access to a folder that is no longer used for backups. */
expect fun releaseAutoBackupFolder(folder: String)

@Composable
expect fun rememberAutoBackupFolderPicker(onResult: (String?) -> Unit): () -> Unit
