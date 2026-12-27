package chat.simplex.app

import chat.simplex.common.platform.deleteAutoBackup
import chat.simplex.common.platform.saveAutoBackup
import java.io.File
import kotlin.test.Test
import kotlin.test.assertContentEquals
import kotlin.test.assertEquals
import kotlin.test.assertFailsWith
import kotlin.test.assertFalse

class AutoBackupFileTest {
  @Test
  fun testNewBackupReplacesPrevious() = withTempDir { tmp ->
    val src = File(tmp.toFile(), "src").also { it.mkdirs() }
    val folder = File(tmp.toFile(), "backups").also { it.mkdirs() }
    val manualExport = File(folder, "simplex-chat.2026-01-01T000000.zip").also { it.writeText("manual") }
    val first = File(src, "simplex-chat.2026-01-02T000000.zip").also { it.writeBytes(byteArrayOf(1, 2)) }
    val second = File(src, "simplex-chat.2026-01-03T000000.zip").also { it.writeBytes(byteArrayOf(3, 4, 5)) }

    val firstSaved = saveAutoBackup(first, folder.absolutePath)
    val secondSaved = saveAutoBackup(second, folder.absolutePath)
    deleteAutoBackup(firstSaved)

    assertEquals(setOf(manualExport.name, second.name), folder.list()!!.toSet())
    assertContentEquals(byteArrayOf(3, 4, 5), File(secondSaved).readBytes())
  }

  @Test
  fun testMissingFolderFailsWithoutLeavingFiles() = withTempDir { tmp ->
    val archive = File(tmp.toFile(), "simplex-chat.2026-01-02T000000.zip").also { it.writeBytes(byteArrayOf(1)) }
    val missing = File(tmp.toFile(), "missing")

    assertFailsWith<Exception> { saveAutoBackup(archive, missing.absolutePath) }
    assertFalse(missing.exists())
  }
}
