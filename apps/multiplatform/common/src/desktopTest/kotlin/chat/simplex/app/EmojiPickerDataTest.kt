package chat.simplex.app

import chat.simplex.common.views.chat.*
import kotlin.test.*

// use this command for testing:
// ./gradlew desktopTest
class EmojiPickerDataTest {
  private val skinToneModifiers = 0x1F3FB..0x1F3FF

  @Test
  fun testBundledDataHasAllCategoriesInOrder() {
    assertEquals(EmojiCategory.entries.toList(), emojiSections.map { it.category })
    emojiSections.forEach { assertTrue(it.emojis.isNotEmpty(), "empty category ${it.category}") }
    assertEquals(1870, emojiSections.sumOf { it.emojis.size })
  }

  @Test
  fun testBundledDataEntries() {
    val all = emojiSections.flatMap { it.emojis }
    assertEquals(all.size, all.map { it.emoji }.toSet().size, "duplicate emoji")
    all.forEach {
      assertTrue(it.emoji.isNotEmpty() && it.name.isNotBlank(), "bad entry $it")
      assertFalse(it.emoji.codePoints().anyMatch { cp -> cp in skinToneModifiers }, "skin tone variant ${it.name}")
    }
    assertEquals(EmojiData("😀", "grinning face"), emojiSections.first().emojis.first())
    assertEquals(EmojiData("🏴󠁧󠁢󠁷󠁬󠁳󠁿", "flag: Wales"), emojiSections.last().emojis.last())
  }

  @Test
  fun testParseEmojiData() {
    val sections = parseEmojiData(sequenceOf("@Smileys & Emotion", "😀\tgrinning face", "", "@Flags", "🏁\tchequered flag", "#️⃣\tkeycap: #"))
    assertEquals(
      listOf(
        EmojiSection(EmojiCategory.Smileys, listOf(EmojiData("😀", "grinning face"))),
        EmojiSection(EmojiCategory.Flags, listOf(EmojiData("🏁", "chequered flag"), EmojiData("#️⃣", "keycap: #"))),
      ),
      sections
    )
  }

  @Test
  fun testParseSkinToneVariant() {
    val sections = parseEmojiData(sequenceOf("@People & Body", "👍\tthumbs up\t👍🏻", "👪\tfamily"))
    assertEquals(listOf(EmojiData("👍", "thumbs up", "👍🏻"), EmojiData("👪", "family")), sections.first().emojis)
  }

  @Test
  fun testBundledSkinToneVariants() {
    val all = emojiSections.flatMap { it.emojis }
    val toned = all.filter { it.lightTone != null }
    assertEquals(305, toned.size)
    toned.forEach {
      val tones = it.lightTone!!.codePoints().toArray().filter { cp -> cp in skinToneModifiers }
      assertTrue(tones.isNotEmpty() && tones.all { cp -> cp == 0x1F3FB }, "bad light tone of ${it.name}")
    }
    fun emoji(name: String) = all.first { it.name == name }
    assertEquals("👍🏽", emoji("thumbs up").withSkinTone(SkinTone.Medium))
    assertEquals("☝🏿", emoji("index pointing up").withSkinTone(SkinTone.Dark))
    assertEquals("🏋🏼‍♀️", emoji("woman lifting weights").withSkinTone(SkinTone.MediumLight))
    assertEquals("🧑🏾‍🤝‍🧑🏾", emoji("people holding hands").withSkinTone(SkinTone.MediumDark))
    assertEquals("👍", emoji("thumbs up").withSkinTone(SkinTone.Default))
    // no tone variants
    assertNull(emoji("family").lightTone)
    assertEquals("😀", emoji("grinning face").withSkinTone(SkinTone.Dark))
  }

  @Test
  fun testMoveInGrid() {
    // sections of 5, 0 and 3 emoji in 3 columns:
    // 0 1 2 | 3 4 | (empty) | 0 1 2
    val sizes = listOf(5, 0, 3)
    fun move(from: EmojiGridPosition?, m: EmojiGridMove) = movedEmojiPosition(sizes, 3, from, m)
    fun p(s: Int, i: Int) = EmojiGridPosition(s, i)
    // from the search field
    assertEquals(p(0, 0), move(null, EmojiGridMove.Down))
    assertEquals(p(0, 0), move(null, EmojiGridMove.Right))
    assertNull(move(null, EmojiGridMove.Up))
    assertNull(move(null, EmojiGridMove.Left))
    // up from the first row returns to search
    assertNull(move(p(0, 2), EmojiGridMove.Up))
    // within a section
    assertEquals(p(0, 4), move(p(0, 1), EmojiGridMove.Down))
    assertEquals(p(0, 1), move(p(0, 4), EmojiGridMove.Up))
    assertEquals(p(0, 3), move(p(0, 2), EmojiGridMove.Right))
    assertEquals(p(0, 2), move(p(0, 3), EmojiGridMove.Left))
    // down to the shorter last row of a section
    assertEquals(p(0, 4), move(p(0, 2), EmojiGridMove.Down))
    // across sections, skipping empty ones, keeping the column where possible
    assertEquals(p(2, 0), move(p(0, 3), EmojiGridMove.Down))
    assertEquals(p(2, 1), move(p(0, 4), EmojiGridMove.Down))
    assertEquals(p(0, 4), move(p(2, 2), EmojiGridMove.Up))
    assertEquals(p(0, 3), move(p(2, 0), EmojiGridMove.Up))
    assertEquals(p(2, 0), move(p(0, 4), EmojiGridMove.Right))
    assertEquals(p(0, 4), move(p(2, 0), EmojiGridMove.Left))
    // the edges stop
    assertEquals(p(0, 0), move(p(0, 0), EmojiGridMove.Left))
    assertEquals(p(2, 2), move(p(2, 2), EmojiGridMove.Right))
    assertEquals(p(2, 1), move(p(2, 1), EmojiGridMove.Down))
    // no emoji at all
    assertNull(movedEmojiPosition(listOf(0), 3, null, EmojiGridMove.Down))
  }

  @Test
  fun testGridItemIndex() {
    val sizes = listOf(5, 3)
    assertEquals(1, emojiGridItemIndex(sizes, withHeaders = true, EmojiGridPosition(0, 0)))
    assertEquals(5, emojiGridItemIndex(sizes, withHeaders = true, EmojiGridPosition(0, 4)))
    assertEquals(7, emojiGridItemIndex(sizes, withHeaders = true, EmojiGridPosition(1, 0)))
    assertEquals(2, emojiGridItemIndex(listOf(3), withHeaders = false, EmojiGridPosition(0, 2)))
  }

  @Test
  fun testParseUnknownGroupFails() {
    assertFailsWith<IllegalArgumentException> { parseEmojiData(sequenceOf("@Component", "🏻\tlight skin tone")) }
  }

  @Test
  fun testSearchEmoji() {
    assertEquals(listOf("❤️"), searchEmoji(emojiSections, "red heart").map { it.emoji })
    assertEquals(searchEmoji(emojiSections, "red heart"), searchEmoji(emojiSections, "  RED Heart "))
    val flags = searchEmoji(emojiSections, "flag: ")
    assertTrue(flags.size > 250, "found ${flags.size} flags")
    assertTrue(searchEmoji(emojiSections, "no such emoji name").isEmpty())
  }
}
