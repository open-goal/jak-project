/*!
 * @file game_text.cpp
 * Builds the XCOMMON.TXT text files.  Each file contains all the strings that appear in the game
 * translated into a language.
 *
 * The decompiler/data/game_text.cpp file extracts text from the game and creates a file that
 * can be read with these functions.
 *
 * Also builds the XSUBTIT.TXT text files.  Each file contains all the strings used as subtitles for
 * cutscenes, hints and ambient speech, along with the timings.
 * This kind of file is completely custom.
 */

#include "game_text_common.h"

#include <algorithm>
#include <queue>

#include "DataObjectGenerator.h"

#include "common/goos/ParseHelpers.h"
#include "common/goos/Reader.h"
#include "common/util/FileUtil.h"
#include "common/util/font/font_utils.h"
#include "common/util/json_util.h"
#include "common/util/string_util.h"

#include "game/runtime.h"

#include "fmt/format.h"

namespace {

/*
(deftype game-text (structure)
  ((id   uint32  :offset-assert 0)
   (text basic   :offset-assert 4)
   )
  )

(deftype game-text-info (basic)
  ((length      int32            :offset-assert 4)
   (language-id int32            :offset-assert 8)
   (group-name  basic            :offset-assert 12)
   (data        game-text :dynamic :offset-assert 16)
   )
  )
 */

std::vector<u8> compile_text_jakx(const std::string& group_name,
                                  int lang,
                                  const GameTextBank& bank) {
  constexpr size_t MAX_ENTRY_LENGTH = 255;
  constexpr int MAX_ENTRIES = 256;
  constexpr int ENTRY_OVERHEAD = 5;
  constexpr size_t COUNT_EXTENDED = 127;

  std::vector<std::string> entries(MAX_ENTRIES);
  for (int i = 0; i < MAX_ENTRIES; i++) {
    entries[i] = std::string(1, (char)i);
  }

  std::unordered_map<std::string, int> unique_line_index;
  std::vector<std::vector<u8>> unique_lines;
  std::vector<int> line_to_unique;
  for (const auto& [id, line] : bank.lines()) {
    auto [it, added] = unique_line_index.try_emplace(line, unique_lines.size());
    if (added) {
      unique_lines.emplace_back(line.begin(), line.end());
    }
    line_to_unique.push_back(it->second);
  }

  std::vector<int> use_count(MAX_ENTRIES);
  std::vector<int> pair_count(MAX_ENTRIES * MAX_ENTRIES);
  while (true) {
    std::fill(use_count.begin(), use_count.end(), 0);
    std::fill(pair_count.begin(), pair_count.end(), 0);
    for (const auto& line : unique_lines) {
      for (size_t i = 0; i < line.size(); i++) {
        use_count[line[i]]++;
        if (i + 1 < line.size()) {
          pair_count[line[i] * MAX_ENTRIES + line[i + 1]]++;
        }
      }
    }
    const auto free_entry = std::find(use_count.begin(), use_count.end(), 0);
    if (free_entry == use_count.end()) {
      break;
    }

    int best_gain = 0;
    int best_pair = -1;
    for (int pair = 0; pair < MAX_ENTRIES * MAX_ENTRIES; pair++) {
      const int count = pair_count[pair];
      const int first = pair / MAX_ENTRIES;
      const int second = pair % MAX_ENTRIES;
      const size_t length = entries[first].size() + entries[second].size();
      if (count < 2 || length > MAX_ENTRY_LENGTH) {
        continue;
      }
      int gain = count - (ENTRY_OVERHEAD + (int)length);
      if (use_count[first] == count) {
        gain += ENTRY_OVERHEAD + entries[first].size();
      }
      if (first != second && use_count[second] == count) {
        gain += ENTRY_OVERHEAD + entries[second].size();
      }
      if (gain > best_gain) {
        best_gain = gain;
        best_pair = pair;
      }
    }
    if (best_pair == -1) {
      break;
    }

    const u8 first = best_pair / MAX_ENTRIES;
    const u8 second = best_pair % MAX_ENTRIES;
    const u8 merged = free_entry - use_count.begin();
    entries[merged] = entries[first] + entries[second];
    for (auto& line : unique_lines) {
      size_t out = 0;
      for (size_t i = 0; i < line.size(); i++) {
        if (i + 1 < line.size() && line[i] == first && line[i + 1] == second) {
          line[out++] = merged;
          i++;
        } else {
          line[out++] = line[i];
        }
      }
      line.resize(out);
    }
  }

  std::vector<int> dictionary_index(MAX_ENTRIES, -1);
  std::vector<u32> dic_index;
  std::vector<u8> dic_data;
  for (int i = 0; i < MAX_ENTRIES; i++) {
    if (use_count[i] > 0) {
      dictionary_index[i] = dic_index.size();
      dic_index.push_back(dic_data.size());
      dic_data.push_back(entries[i].size());
      dic_data.insert(dic_data.end(), entries[i].begin(), entries[i].end());
    }
  }

  std::vector<u32> unique_line_offsets;
  std::vector<u8> text_data;
  for (const auto& line : unique_lines) {
    unique_line_offsets.push_back(text_data.size());
    if (line.size() < COUNT_EXTENDED) {
      text_data.push_back(line.size());
    } else {
      text_data.push_back(COUNT_EXTENDED);
      size_t remaining = line.size() - COUNT_EXTENDED;
      for (; remaining >= 0xff; remaining -= 0xff) {
        text_data.push_back(0xff);
      }
      text_data.push_back(remaining);
    }
    for (u8 entry : line) {
      text_data.push_back(dictionary_index[entry]);
    }
  }

  DataObjectGenerator gen;
  gen.add_type_tag("game-text-info");
  gen.add_word(bank.lines().size());          // length
  gen.add_word(lang);                         // language-id
  gen.add_ref_to_string_in_pool(group_name);  // group-name
  const int dic_index_ptr = gen.add_word(0);
  const int dic_data_ptr = gen.add_word(0);
  const int text_ptr = gen.add_word(0);
  const int text_data_ptr = gen.add_word(0);

  const auto add_bytes = [&](const std::vector<u8>& bytes) {
    for (size_t i = 0; i < bytes.size(); i += 4) {
      u32 word = 0;
      memcpy(&word, bytes.data() + i, std::min<size_t>(4, bytes.size() - i));
      gen.add_word(word);
    }
  };

  gen.link_word_to_word(dic_index_ptr, gen.words());
  for (u32 offset : dic_index) {
    gen.add_word(offset);
  }
  gen.link_word_to_word(dic_data_ptr, gen.words());
  add_bytes(dic_data);
  gen.link_word_to_word(text_data_ptr, gen.words());
  add_bytes(text_data);

  gen.link_word_to_word(text_ptr, gen.words());
  size_t line_idx = 0;
  for (const auto& [id, line] : bank.lines()) {
    gen.add_word(id);
    gen.add_word(unique_line_offsets.at(line_to_unique.at(line_idx++)));
  }
  gen.add_word(0xffffffff);
  gen.add_word(0);

  return gen.generate_v2();
}

/*!
 * Write game text data to a file. Uses the V2 object format which is identical between GOAL and
 * OpenGOAL, so this should produce exactly identical files to what is found in the game.
 */
void compile_text(GameTextDB& db, const std::string& output_prefix) {
  for (const auto& [group_name, banks] : db.groups()) {
    for (const auto& [lang, bank] : banks) {
      if (db.version() == GameTextVersion::JAKX) {
        auto data = compile_text_jakx(group_name, lang, *bank);
        auto file_group = str_util::to_upper(group_name).substr(0, 6);
        file_util::create_dir_if_needed(file_util::get_file_path({"out", output_prefix, "iso"}));
        file_util::write_binary_file(
            file_util::get_file_path(
                {"out", output_prefix, "iso", fmt::format("{}{}.TXT", lang, file_group)}),
            data.data(), data.size());
        continue;
      }
      DataObjectGenerator gen;
      gen.add_type_tag("game-text-info");  // type
      gen.add_word(bank->lines().size());  // length
      gen.add_word(lang);                  // language-id
      // this string is found in the string pool.
      gen.add_ref_to_string_in_pool(group_name);  // group-name

      // now add all the datas: (the lines are already sorted by id)
      for (auto& [id, line] : bank->lines()) {
        gen.add_word(id);  // id
        // these strings must be in the string pool, as sometimes there are duplicate
        // strings in a single language, and these strings should be stored once and have multiple
        // references to them.
        gen.add_ref_to_string_in_pool(line);  // text
      }

      auto data = gen.generate_v2();

      file_util::create_dir_if_needed(file_util::get_file_path({"out", output_prefix, "iso"}));
      file_util::write_binary_file(
          file_util::get_file_path({"out", output_prefix, "iso",
                                    fmt::format("{}{}.TXT", lang, str_util::to_upper(group_name))}),
          data.data(), data.size());
    }
  }
}

/*!
 * Write game subtitle data to a file. Uses the V2 object format which is identical between GOAL and
 * OpenGOAL.
 */
void compile_subtitles_v1(GameSubtitleDB& db, const std::string& output_prefix) {
  for (const auto& [lang, bank] : db.m_banks) {
    // get font encoding information
    auto font = get_font_bank(bank->m_text_version);

    // convert speakers once.
    auto speakers_converted = bank->m_speakers;
    for (auto& [id, name] : speakers_converted) {
      // convert name in-place. we copied the map earlier so this is safe.
      // the subtitle lines have the speaker "id" stored in them, which is the map key here.
      name = font->convert_utf8_to_game(name);
    }

    DataObjectGenerator gen;
    gen.add_type_tag("subtitle-text-info");  // type
    gen.add_word(bank->m_scenes.size());     // length
    gen.add_word(lang);                      // lang
    gen.add_word(0);                         // dummy

    // fifo queue for scene data arrays
    std::queue<int> array_link_sources;
    // now add all the scene infos
    for (auto& [name, scene] : bank->m_scenes) {
      gen.add_word((u16)(scene.is_cutscene ? 0 : 2) |
                   (scene.m_lines.size() << 16));  // kind (lower 16 bits), length (upper 16 bits)

      array_link_sources.push(gen.words());
      gen.add_word(0);  // keyframes (linked later)

      gen.add_ref_to_string_in_pool(name);
      gen.add_word(scene.m_hint_id);
    }
    // now add all the scene *data!* (keyframes)
    for (auto& [name, scene] : bank->m_scenes) {
      // link inline-array with reference from earlier
      gen.link_word_to_word(array_link_sources.front(), gen.words());
      array_link_sources.pop();

      for (auto& subtitle : scene.m_lines) {
        gen.add_word(subtitle.metadata.frame_start);                               // frame
        gen.add_ref_to_string_in_pool(font->convert_utf8_to_game(subtitle.text));  // line
        // speaker
        if (subtitle.metadata.speaker.empty()) {
          gen.add_ref_to_string_in_pool("");
        } else {
          auto it = speakers_converted.find(subtitle.metadata.speaker);
          if (it == speakers_converted.end()) {
            throw std::runtime_error(fmt::format("in file `{}`: could not find speaker {}",
                                                 bank->m_file_path, subtitle.metadata.speaker));
          }
          gen.add_ref_to_string_in_pool(it->second);
        }
        gen.add_word(subtitle.metadata.offscreen);  // offscreen
      }
    }

    auto data = gen.generate_v2();

    file_util::create_dir_if_needed(file_util::get_file_path({"out", output_prefix, "iso"}));
    file_util::write_binary_file(
        file_util::get_file_path({"out", output_prefix, "iso",
                                  fmt::format("{}{}.TXT", lang, str_util::to_upper("subtit"))}),
        data.data(), data.size());
  }
}

/*!
 * Write game subtitle2 data to a file. Uses the V2 object format which is identical between GOAL
 * and OpenGOAL.
 */
void compile_subtitles_v2(GameSubtitleDB& db, const std::string& output_prefix) {
  for (const auto& [lang, bank] : db.m_banks) {
    auto font = get_font_bank(bank->m_text_version);
    DataObjectGenerator gen;
    if (get_text_version_name(bank->m_text_version) == "jak3") {
      gen.add_type_tag("subtitle3-text-info");  // type
    } else {
      gen.add_type_tag("subtitle2-text-info");  // type
    }
    gen.add_word((bank->m_scenes.size() & 0xffff) | (1 << 16));  // length (lo) + version (hi)
    // note: we add 1 because "none" isn't included
    gen.add_word((lang & 0xffff) | ((bank->m_speakers.size() + 1) << 16));  // lang + speaker-length
    int speaker_array_link = gen.add_word(0);  // speaker array (dummy for now)

    // fifo queue for scene data arrays
    std::queue<int> array_link_sources;
    // now add all the scenes inline
    for (auto& [name, scene] : bank->m_scenes) {
      gen.add_ref_to_string_in_pool(name);  // scene name
      gen.add_word(scene.m_lines.size());   // line amount
      array_link_sources.push(gen.words());
      gen.add_word(0);  // line array (linked later)
    }
    // now add all the line arrays and link them to their scene
    for (auto& [name, scene] : bank->m_scenes) {
      // link inline-array with reference from earlier
      gen.link_word_to_word(array_link_sources.front(), gen.words());
      array_link_sources.pop();

      for (auto& line : scene.m_lines) {
        gen.add_word_float(static_cast<float>(line.metadata.frame_start));  // start frame
        gen.add_word_float(static_cast<float>(line.metadata.frame_end));    // end frame
        if (line.metadata.merge) {
          gen.add_symbol_link("#f");
        } else {
          if (font->is_language_id_korean(lang)) {
            gen.add_ref_to_string_in_pool(
                font->convert_utf8_to_game_korean(line.text));  // line text
          } else {
            gen.add_ref_to_string_in_pool(font->convert_utf8_to_game(line.text));  // line text
          }
        }
        u16 speaker = bank->speaker_enum_value_from_name(line.metadata.speaker);
        u16 flags = 0;
        flags |= line.metadata.offscreen << 0;
        flags |= line.metadata.merge << 1;
        gen.add_word(speaker | (flags << 16));  // speaker (lo) + flags (hi)
      }
    }
    // now write the array of strings for the speakers
    // key word array -- it has to be in the right order.
    gen.link_word_to_word(speaker_array_link, gen.words());
    const auto localized_speakers = bank->speaker_names_ordered_by_enum_value();
    for (auto& speaker_localized : localized_speakers) {
      // No need to check for invalid speakers here, they are checked at the scene line level above
      // and throw an error
      if (font->is_language_id_korean(lang)) {
        gen.add_ref_to_string_in_pool(font->convert_utf8_to_game_korean(speaker_localized));
      } else {
        gen.add_ref_to_string_in_pool(font->convert_utf8_to_game(speaker_localized));
      }
    }

    auto data = gen.generate_v2();

    file_util::create_dir_if_needed(file_util::get_file_path({"out", output_prefix, "iso"}));
    auto file_name = get_text_version_name(bank->m_text_version) == "jak3" ? "subti3" : "subti2";
    file_util::write_binary_file(
        file_util::get_file_path({"out", output_prefix, "iso",
                                  fmt::format("{}{}.TXT", lang, str_util::to_upper(file_name))}),
        data.data(), data.size());
  }
}
}  // namespace

/*!
 * Read a game text description file and generate GOAL objects.
 */
void compile_game_text(const std::vector<GameTextDefinitionFile>& files,
                       GameTextDB& db,
                       const std::string& output_prefix) {
  goos::Reader reader;
  for (auto& file : files) {
    if (file.format == GameTextDefinitionFile::Format::GOAL) {
      lg::print("[Build Game Text] GOAL {}\n", file.file_path);
      auto code = reader.read_from_file({file.file_path});
      parse_text_goal(code, db, file);
    } else if (file.format == GameTextDefinitionFile::Format::JSON) {
      lg::print("[Build Game Text] JSON {}\n", file.file_path);
      auto file_path = file_util::get_jak_project_dir() / file.file_path;
      auto json = parse_commented_json(file_util::read_text_file(file_path), file.file_path);
      parse_text_json(json, db, file);
    }
  }
  compile_text(db, output_prefix);
}

void compile_game_subtitles(const std::vector<GameSubtitleDefinitionFile>& files,
                            GameSubtitleDB& db,
                            const std::string& output_prefix) {
  goos::Reader reader;
  if (db.m_subtitle_version == GameSubtitleDB::SubtitleFormat::V1) {
    for (auto& file : files) {
      lg::print("[Build Game Subtitle V1] {}:{}\n", file.lines_path, file.meta_path);
      db.init_banks_from_file(file);
    }
    compile_subtitles_v1(db, output_prefix);
  } else {
    for (auto& file : files) {
      lg::print("[Build Game Subtitle V2] {}:{}\n", file.lines_path, file.meta_path);
      db.init_banks_from_file(file);
    }
    compile_subtitles_v2(db, output_prefix);
  }
}
