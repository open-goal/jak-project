#include "kmemcard.h"

#include <algorithm>
#include <array>
#include <cstdio>
#include <cstring>
#include <string>
#include <vector>

#include "common/log/log.h"
#include "common/util/Assert.h"
#include "common/util/FileUtil.h"

#include "game/kernel/common/kmemcard.h"
#include "game/kernel/common/kscheme.h"

#include "fmt/format.h"

namespace jakx {

namespace {
constexpr const char* SAVE_DIR_NAME = "BASCUS-97429JakXSave";
constexpr const char* COMMON_FILE_NAME = SAVE_DIR_NAME;
constexpr const char* PATCH_FILE_NAME = "patch.bin";
constexpr const char* GHOST_FILE_NAME = "ghost.bin";

constexpr u32 SAVE_MAGIC = 0xc0dfaced;
constexpr u32 CARD_HANDLE = 2;
constexpr u32 CARD_KB_REQUIRED = 984;
constexpr s32 NUM_SAVE_FILES = 5;
constexpr s32 SAVE_DATA_SIZE = 0x6400;
constexpr s32 COMMON_FILE_SIZE = 0x400;
constexpr s32 COMMON_HEADER_SIZE = 0xc;
constexpr s32 PATCH_FILE_SIZE = 0x80000;
constexpr s32 PATCH_HEADER_SIZE = 0x10;
constexpr s32 PATCH_MAX_DATA_SIZE = PATCH_FILE_SIZE - PATCH_HEADER_SIZE;
constexpr s32 GHOST_SIZE = 0x2800;
constexpr s32 GHOST_FILE_SIZE = 0x3c000;

struct SaveHeader {
  u32 save_count;
  u32 crc;
  u32 magic;
  u8 summary[MC_SUMMARY_SIZE];
  u8 pad[0x390];
  u32 save_count2;
};
static_assert(sizeof(SaveHeader) == 0x400, "SaveHeader size");
constexpr s32 SAVE_FOOTER_OFFSET = sizeof(SaveHeader) + SAVE_DATA_SIZE;
constexpr s32 SAVE_FILE_SIZE = SAVE_FOOTER_OFFSET + sizeof(SaveHeader);

struct SaveFile {
  std::string name;
  s32 slot = -1;
  u32 save_count = 0;
  bool valid = false;
  u8 summary[MC_SUMMARY_SIZE] = {};
};

struct SaveSlot {
  s32 file = -1;
  u32 save_count = 0;
};

struct SaveCard {
  std::array<SaveFile, NUM_SAVE_FILES> files;
  std::array<SaveSlot, MC_NUM_SLOTS> slots;
};

enum class McOpKind {
  NO_OP,
  SAVE,
  SAVE_COMMON,
  SAVE_PATCH,
  SAVE_GHOST,
  LOAD,
  LOAD_COMMON,
  LOAD_PATCH,
  LOAD_GHOST,
};

struct McOp {
  McOpKind kind = McOpKind::NO_OP;
  McStatusCode result = McStatusCode::OK;
  s32 index = 0;
  Ptr<u8> data;
  Ptr<u8> summary;
};

McOp mc_op;
s32 mc_last_slot = -1;

u32 mc_crc(const u8* data, s32 size) {
  return size == 0 ? 0 : crc32(data, size);
}

fs::path save_path(const std::string& name) {
  return file_util::get_user_memcard_dir(GameVersion::JakX) / SAVE_DIR_NAME / name;
}

std::string save_file_name(s32 file, s32 slot, u32 save_count) {
  return fmt::format("save{}-{}-{:08x}.bin", file, slot, save_count);
}

std::vector<u8> read_file(const fs::path& path) {
  std::error_code ec;
  if (!fs::is_regular_file(path, ec)) {
    return {};
  }
  return file_util::read_binary_file(path);
}

bool write_file(const fs::path& path, const void* data, size_t size) {
  file_util::create_dir_if_needed_for_file(path);
  auto fd = file_util::open_file(path, "wb");
  if (!fd) {
    lg::error("[MC] failed to open {} for writing", path.string());
    return false;
  }
  bool ok = fwrite(data, size, 1, fd) == 1;
  ok = fclose(fd) == 0 && ok;
  if (!ok) {
    lg::error("[MC] failed to write {}", path.string());
  }
  return ok;
}

bool parse_save_file_name(const std::string& name, s32* file_idx, SaveFile* out) {
  char file_char, slot_char;
  u32 save_count;
  if (name.size() != save_file_name(0, 0, 0).size() || !name.ends_with(".bin") ||
      sscanf(name.c_str(), "save%1c-%1c-%8x", &file_char, &slot_char, &save_count) != 3) {
    return false;
  }
  *file_idx = file_char - '0';
  if (*file_idx < 0 || *file_idx >= NUM_SAVE_FILES) {
    return false;
  }
  out->name = name;
  if (slot_char >= '0' && slot_char < '0' + MC_NUM_SLOTS) {
    out->slot = slot_char - '0';
    out->save_count = save_count;
  }
  return true;
}

bool check_save_headers(const SaveHeader& header, const SaveHeader& footer, u32 save_count) {
  return save_count != 0 && header.magic == SAVE_MAGIC && footer.magic == SAVE_MAGIC &&
         header.save_count == save_count && header.save_count2 == save_count &&
         footer.save_count == save_count && footer.save_count2 == save_count &&
         header.crc == footer.crc;
}

void probe_save_file(SaveFile* file) {
  file->valid = false;
  if (file->slot < 0) {
    return;
  }
  auto fd = file_util::open_file(save_path(file->name), "rb");
  if (!fd) {
    return;
  }
  SaveHeader header, footer;
  if (fread(&header, sizeof(SaveHeader), 1, fd) == 1 &&
      fseek(fd, SAVE_FOOTER_OFFSET, SEEK_SET) == 0 &&
      fread(&footer, sizeof(SaveHeader), 1, fd) == 1 &&
      check_save_headers(header, footer, file->save_count)) {
    file->valid = true;
    memcpy(file->summary, header.summary, MC_SUMMARY_SIZE);
  }
  fclose(fd);
}

SaveCard scan_card() {
  SaveCard card;
  std::vector<std::string> names;
  std::error_code ec;
  for (fs::directory_iterator it(save_path(""), ec), end; !ec && it != end; it.increment(ec)) {
    names.push_back(it->path().filename().string());
  }
  std::sort(names.begin(), names.end());

  for (const auto& name : names) {
    s32 idx;
    SaveFile file;
    if (!parse_save_file_name(name, &idx, &file)) {
      continue;
    }
    probe_save_file(&file);
    auto& current = card.files[idx];
    if (!current.name.empty()) {
      bool replace = file.valid && (!current.valid || file.save_count > current.save_count);
      lg::warn("[MC] {} and {} use the same file index, ignoring {}", current.name, file.name,
               replace ? current.name : file.name);
      if (!replace) {
        continue;
      }
    }
    current = file;
  }

  for (s32 i = 0; i < NUM_SAVE_FILES; i++) {
    const auto& file = card.files[i];
    if (file.valid) {
      auto& slot = card.slots[file.slot];
      if (slot.file < 0 || file.save_count > slot.save_count) {
        slot.file = i;
        slot.save_count = file.save_count;
      }
    }
  }
  return card;
}

s32 pick_save_file(const SaveCard& card) {
  for (s32 i = 0; i < NUM_SAVE_FILES; i++) {
    if (card.files[i].slot < 0) {
      return i;
    }
  }
  for (s32 i = 0; i < NUM_SAVE_FILES; i++) {
    for (s32 j = i + 1; j < NUM_SAVE_FILES; j++) {
      if (card.files[i].slot == card.files[j].slot) {
        return card.slots[card.files[i].slot].file == i ? j : i;
      }
    }
  }
  return -1;
}

bool create_missing_files() {
  auto missing = [](const std::string& name) {
    std::error_code ec;
    return !fs::exists(save_path(name), ec);
  };
  bool ok = true;

  if (missing(COMMON_FILE_NAME)) {
    std::vector<u8> common(COMMON_FILE_SIZE);
    u32 crc = mc_crc(common.data() + COMMON_HEADER_SIZE, COMMON_FILE_SIZE - COMMON_HEADER_SIZE);
    memcpy(common.data(), &SAVE_MAGIC, 4);
    memcpy(common.data() + 4, &crc, 4);
    ok &= write_file(save_path(COMMON_FILE_NAME), common.data(), common.size());
  }
  if (missing(PATCH_FILE_NAME)) {
    std::vector<u8> patch(PATCH_FILE_SIZE);
    memcpy(patch.data(), &SAVE_MAGIC, 4);
    ok &= write_file(save_path(PATCH_FILE_NAME), patch.data(), patch.size());
  }
  if (missing(GHOST_FILE_NAME)) {
    std::vector<u8> ghost(GHOST_FILE_SIZE);
    ok &= write_file(save_path(GHOST_FILE_NAME), ghost.data(), ghost.size());
  }

  auto card = scan_card();
  for (s32 i = 0; i < NUM_SAVE_FILES; i++) {
    if (card.files[i].name.empty()) {
      std::vector<u8> save(SAVE_FILE_SIZE);
      ok &= write_file(save_path(save_file_name(i, i % MC_NUM_SLOTS, 0)), save.data(), save.size());
    }
  }
  return ok;
}

McStatusCode save_game(s32 slot, const u8* data, const u8* summary) {
  if (slot < 0 || slot >= MC_NUM_SLOTS) {
    return McStatusCode::INTERNAL_ERROR;
  }
  auto card = scan_card();
  s32 file_idx = pick_save_file(card);
  if (file_idx < 0) {
    return McStatusCode::INTERNAL_ERROR;
  }

  u32 save_count = std::max(card.slots[slot].save_count + 1, 1u);
  auto path = save_path(save_file_name(file_idx, slot, save_count));
  std::error_code ec;
  fs::rename(save_path(card.files[file_idx].name), path, ec);
  if (ec) {
    lg::error("[MC] failed to rename {} to {}: {}", card.files[file_idx].name, path.string(),
              ec.message());
    return McStatusCode::WRITE_ERROR;
  }

  SaveHeader header = {};
  header.save_count = save_count;
  header.crc = mc_crc(data, SAVE_DATA_SIZE);
  header.magic = SAVE_MAGIC;
  memcpy(header.summary, summary, MC_SUMMARY_SIZE);
  header.save_count2 = save_count;

  std::vector<u8> file(SAVE_FILE_SIZE);
  memcpy(file.data(), &header, sizeof(SaveHeader));
  memcpy(file.data() + sizeof(SaveHeader), data, SAVE_DATA_SIZE);
  memcpy(file.data() + SAVE_FOOTER_OFFSET, &header, sizeof(SaveHeader));
  if (!write_file(path, file.data(), file.size())) {
    return McStatusCode::WRITE_ERROR;
  }
  mc_last_slot = slot;
  return McStatusCode::OK;
}

McStatusCode load_game(s32 slot, u8* data) {
  if (slot < 0 || slot >= MC_NUM_SLOTS) {
    return McStatusCode::INTERNAL_ERROR;
  }
  auto card = scan_card();
  if (card.slots[slot].file < 0) {
    return McStatusCode::NO_MEMORY;
  }

  auto file = read_file(save_path(card.files[card.slots[slot].file].name));
  if (file.size() < SAVE_FILE_SIZE) {
    return McStatusCode::READ_ERROR;
  }
  SaveHeader header, footer;
  memcpy(&header, file.data(), sizeof(SaveHeader));
  memcpy(&footer, file.data() + SAVE_FOOTER_OFFSET, sizeof(SaveHeader));
  const u8* save_data = file.data() + sizeof(SaveHeader);
  if (!check_save_headers(header, footer, card.slots[slot].save_count) ||
      header.crc != mc_crc(save_data, SAVE_DATA_SIZE)) {
    return McStatusCode::READ_ERROR;
  }
  memcpy(data, save_data, SAVE_DATA_SIZE);
  mc_last_slot = slot;
  return McStatusCode::OK;
}

McStatusCode save_common(u8* data) {
  u32 crc = mc_crc(data + COMMON_HEADER_SIZE, COMMON_FILE_SIZE - COMMON_HEADER_SIZE);
  memcpy(data, &SAVE_MAGIC, 4);
  memcpy(data + 4, &crc, 4);
  return write_file(save_path(COMMON_FILE_NAME), data, COMMON_FILE_SIZE)
             ? McStatusCode::OK
             : McStatusCode::WRITE_ERROR;
}

McStatusCode load_common(u8* data) {
  auto file = read_file(save_path(COMMON_FILE_NAME));
  memset(data, 0, COMMON_FILE_SIZE);
  if (file.empty()) {
    u32 crc = mc_crc(data + COMMON_HEADER_SIZE, COMMON_FILE_SIZE - COMMON_HEADER_SIZE);
    memcpy(data, &SAVE_MAGIC, 4);
    memcpy(data + 4, &crc, 4);
    return McStatusCode::OK;
  }
  memcpy(data, file.data(), std::min<size_t>(file.size(), COMMON_FILE_SIZE));
  u32 magic, crc;
  memcpy(&magic, data, 4);
  memcpy(&crc, data + 4, 4);
  bool ok = magic == SAVE_MAGIC &&
            crc == mc_crc(data + COMMON_HEADER_SIZE, COMMON_FILE_SIZE - COMMON_HEADER_SIZE);
  return ok ? McStatusCode::OK : McStatusCode::READ_ERROR;
}

u32 patch_data_size(const u8* patch) {
  u32 size;
  memcpy(&size, patch + 0xc, 4);
  return std::min<u32>(size, PATCH_MAX_DATA_SIZE);
}

McStatusCode save_patch(u8* data) {
  u32 size = patch_data_size(data);
  u32 crc = mc_crc(data + PATCH_HEADER_SIZE, size);
  memcpy(data, &SAVE_MAGIC, 4);
  memcpy(data + 4, &crc, 4);
  memcpy(data + 0xc, &size, 4);
  auto file = read_file(save_path(PATCH_FILE_NAME));
  file.resize(PATCH_FILE_SIZE);
  memcpy(file.data(), data, PATCH_HEADER_SIZE + size);
  return write_file(save_path(PATCH_FILE_NAME), file.data(), file.size())
             ? McStatusCode::OK
             : McStatusCode::WRITE_ERROR;
}

McStatusCode load_patch(u8* data) {
  auto file = read_file(save_path(PATCH_FILE_NAME));
  memset(data, 0, PATCH_HEADER_SIZE);
  if (file.size() < PATCH_HEADER_SIZE) {
    memcpy(data, &SAVE_MAGIC, 4);
    return McStatusCode::OK;
  }
  memcpy(data, file.data(), PATCH_HEADER_SIZE);
  u32 version;
  memcpy(&version, data + 8, 4);
  u32 size = version == 0 ? 0 : patch_data_size(data);
  if (size + PATCH_HEADER_SIZE > file.size()) {
    return McStatusCode::READ_ERROR;
  }
  memcpy(data + 0xc, &size, 4);
  memcpy(data + PATCH_HEADER_SIZE, file.data() + PATCH_HEADER_SIZE, size);
  u32 magic, crc;
  memcpy(&magic, data, 4);
  memcpy(&crc, data + 4, 4);
  bool ok = magic == SAVE_MAGIC && crc == mc_crc(data + PATCH_HEADER_SIZE, size);
  return ok ? McStatusCode::OK : McStatusCode::READ_ERROR;
}

McStatusCode save_ghost(s32 index, const u8* data) {
  if (index < 0 || index >= GHOST_FILE_SIZE / GHOST_SIZE) {
    return McStatusCode::WRITE_ERROR;
  }
  auto file = read_file(save_path(GHOST_FILE_NAME));
  file.resize(GHOST_FILE_SIZE);
  memcpy(file.data() + index * GHOST_SIZE, data, GHOST_SIZE);
  return write_file(save_path(GHOST_FILE_NAME), file.data(), file.size())
             ? McStatusCode::OK
             : McStatusCode::WRITE_ERROR;
}

McStatusCode load_ghost(s32 index, u8* data) {
  if (index < 0 || index >= GHOST_FILE_SIZE / GHOST_SIZE) {
    return McStatusCode::READ_ERROR;
  }
  auto file = read_file(save_path(GHOST_FILE_NAME));
  file.resize(GHOST_FILE_SIZE);
  memcpy(data, file.data() + index * GHOST_SIZE, GHOST_SIZE);
  return McStatusCode::OK;
}

McStatusCode run_op(McOp op) {
  switch (op.kind) {
    case McOpKind::SAVE:
    case McOpKind::SAVE_COMMON:
    case McOpKind::SAVE_PATCH:
    case McOpKind::SAVE_GHOST:
      if (!create_missing_files()) {
        return McStatusCode::WRITE_ERROR;
      }
      break;
    default:
      break;
  }

  switch (op.kind) {
    case McOpKind::SAVE:
      return save_game(op.index, op.data.c(), op.summary.c());
    case McOpKind::SAVE_COMMON:
      return save_common(op.data.c());
    case McOpKind::SAVE_PATCH:
      return save_patch(op.data.c());
    case McOpKind::SAVE_GHOST:
      return save_ghost(op.index, op.data.c());
    case McOpKind::LOAD:
      return load_game(op.index, op.data.c());
    case McOpKind::LOAD_COMMON:
      return load_common(op.data.c());
    case McOpKind::LOAD_PATCH:
      return load_patch(op.data.c());
    case McOpKind::LOAD_GHOST:
      return load_ghost(op.index, op.data.c());
    default:
      ASSERT_NOT_REACHED();
  }
}

u64 start_op(McOpKind kind, s32 index, Ptr<u8> data, Ptr<u8> summary = Ptr<u8>()) {
  if (mc_op.kind != McOpKind::NO_OP) {
    return 0;
  }
  mc_op.kind = kind;
  mc_op.result = McStatusCode::BUSY;
  mc_op.index = index;
  mc_op.data = data;
  mc_op.summary = summary;
  return 1;
}

u64 finish_op(McStatusCode result) {
  if (mc_op.kind != McOpKind::NO_OP) {
    return 0;
  }
  mc_op.result = result;
  return 1;
}
}  // namespace

void kmemcard_init_globals() {
  mc_op = {};
  mc_last_slot = -1;
}

void MC_run() {
  if (mc_op.kind != McOpKind::NO_OP) {
    mc_op.result = run_op(mc_op);
    mc_op.kind = McOpKind::NO_OP;
  }
}

u32 MC_check_result() {
  return (u32)mc_op.result;
}

void MC_get_status(s32 card_idx, Ptr<McSlotInfo> info) {
  memset(info.c(), 0, sizeof(McSlotInfo));
  info->known = 1;
  info->last_file = -1;
  info->mem_required = CARD_KB_REQUIRED;
  if (card_idx != 0) {
    return;
  }

  info->handle = CARD_HANDLE;
  info->formatted = 1;
  info->inited = 1;
  info->last_file = mc_last_slot;
  info->mem_actual = CARD_KB_REQUIRED;
  auto card = scan_card();
  for (s32 i = 0; i < MC_NUM_SLOTS; i++) {
    if (card.slots[i].file >= 0) {
      info->files[i].present = 1;
      memcpy(info->files[i].summary, card.files[card.slots[i].file].summary, MC_SUMMARY_SIZE);
    }
  }
}

u64 MC_format(s32 /*card_idx*/) {
  return finish_op(McStatusCode::OK);
}

u64 MC_unformat(s32 /*card_idx*/) {
  return finish_op(McStatusCode::OK);
}

u64 MC_createfile(s32 /*param*/, Ptr<u8> /*data*/) {
  if (mc_op.kind != McOpKind::NO_OP) {
    return 0;
  }
  return finish_op(create_missing_files() ? McStatusCode::OK : McStatusCode::WRITE_ERROR);
}

u64 MC_save(s32 /*card_idx*/, s32 file_idx, Ptr<u8> save_data, Ptr<u8> save_summary_data) {
  return start_op(McOpKind::SAVE, file_idx, save_data, save_summary_data);
}

u64 MC_load(s32 /*card_idx*/, s32 file_idx, Ptr<u8> data) {
  return start_op(McOpKind::LOAD, file_idx, data);
}

u64 MC_save_common(s32 /*card_idx*/, Ptr<u8> data) {
  return start_op(McOpKind::SAVE_COMMON, 0, data);
}

u64 MC_save_patch(s32 /*card_idx*/, Ptr<u8> data) {
  return start_op(McOpKind::SAVE_PATCH, 0, data);
}

u64 MC_save_ghost(s32 /*card_idx*/, s32 ghost_idx, Ptr<u8> data) {
  return start_op(McOpKind::SAVE_GHOST, ghost_idx, data);
}

u64 MC_load_common(s32 /*card_idx*/, Ptr<u8> data) {
  return start_op(McOpKind::LOAD_COMMON, 0, data);
}

u64 MC_load_patch(s32 /*card_idx*/, Ptr<u8> data) {
  return start_op(McOpKind::LOAD_PATCH, 0, data);
}

u64 MC_load_ghost(s32 /*card_idx*/, s32 ghost_idx, Ptr<u8> data) {
  return start_op(McOpKind::LOAD_GHOST, ghost_idx, data);
}

u64 MC_get_secrets() {
  u64 secrets = 0;
  // we only check for jak 1-3 saves. if we have one of each, we also unlock the daxter and
  // ratchet deadlocked rewards.
  if (pc_game_has_save(GameVersion::Jak1)) {
    secrets |= MC_SECRET_JAK1;
  }
  if (pc_game_has_save(GameVersion::Jak2)) {
    secrets |= MC_SECRET_JAK2;
  }
  if (pc_game_has_save(GameVersion::Jak3)) {
    secrets |= MC_SECRET_JAK3;
  }
  if (secrets == MC_SECRETS_ALL_JAK) {
    secrets |= MC_SECRET_RATCHET;
  }
  return secrets;
}
}  // namespace jakx
