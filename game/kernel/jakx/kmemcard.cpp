#include "kmemcard.h"

#include <algorithm>
#include <cstdio>
#include <cstring>
#include <vector>

#include "common/util/Assert.h"
#include "common/util/FileUtil.h"

#include "game/kernel/common/kmemcard.h"

namespace jakx {

namespace {
constexpr const char* SAVE_DIR_NAME = "BASCUS-97429AYBABTU!";
constexpr u32 EXTRA_FILE_MAGIC = 0xc0dfaced;
constexpr s32 COMMON_SIZE = 0x400;
constexpr s32 PATCH_HEADER_SIZE = 0x10;
constexpr s32 PATCH_MAX_DATA_SIZE = 0x7fff0;
constexpr s32 GHOST_SIZE = 0x2800;
constexpr s32 GHOST_FILE_SIZE = 0x3c000;

enum class ExtraOpKind : u32 {
  NO_OP = 0,
  SAVE_COMMON = 6,
  SAVE_PATCH = 7,
  SAVE_GHOST = 8,
  LOAD_COMMON = 9,
  LOAD_PATCH = 10,
  LOAD_GHOST = 11,
};

struct ExtraOp {
  ExtraOpKind kind = ExtraOpKind::NO_OP;
  McStatusCode result = McStatusCode::OK;
  s32 index = 0;
  Ptr<u8> data;
};

ExtraOp extra_op;
bool extra_op_is_latest = false;
bool common_op_was_started = false;

bool common_op_busy() {
  return common_op_was_started && ::MC_check_result() == (u32)McStatusCode::BUSY;
}

u32 mc_crc(const u8* data, size_t size) {
  u32 crc = 0xffffffff;
  for (size_t i = 0; i < size; i++) {
    crc ^= data[i];
    for (int bit = 0; bit < 8; bit++) {
      crc = (crc & 1) ? (crc >> 1) ^ 0xedb88320 : crc >> 1;
    }
  }
  return ~crc;
}

fs::path extra_file_path(ExtraOpKind kind) {
  auto save_dir = file_util::get_user_memcard_dir(GameVersion::JakX) / SAVE_DIR_NAME;
  switch (kind) {
    case ExtraOpKind::SAVE_COMMON:
    case ExtraOpKind::LOAD_COMMON:
      return save_dir / SAVE_DIR_NAME;
    case ExtraOpKind::SAVE_PATCH:
    case ExtraOpKind::LOAD_PATCH:
      return save_dir / "patch.bin";
    default:
      return save_dir / "ghost.bin";
  }
}

std::vector<u8> read_extra_file(const fs::path& path) {
  if (!fs::exists(path)) {
    return {};
  }
  return file_util::read_binary_file(path);
}

bool write_extra_file(const fs::path& path, const u8* data, size_t size) {
  file_util::create_dir_if_needed_for_file(path.string());
  auto fd = file_util::open_file(path.string().c_str(), "wb");
  if (!fd) {
    return false;
  }
  bool ok = fwrite(data, size, 1, fd) == 1;
  return fclose(fd) == 0 && ok;
}

u32 patch_data_size(const u8* patch) {
  u32 size;
  memcpy(&size, patch + 0xc, 4);
  return std::min<u32>(size, PATCH_MAX_DATA_SIZE);
}

void pc_extra_file_synch() {
  auto path = extra_file_path(extra_op.kind);
  u8* data = extra_op.data.c();
  u32 magic = EXTRA_FILE_MAGIC;
  bool ok = true;
  bool valid = true;

  switch (extra_op.kind) {
    case ExtraOpKind::SAVE_COMMON: {
      u32 crc = mc_crc(data + 0xc, COMMON_SIZE - 0xc);
      memcpy(data, &magic, 4);
      memcpy(data + 4, &crc, 4);
      ok = write_extra_file(path, data, COMMON_SIZE);
    } break;
    case ExtraOpKind::SAVE_PATCH: {
      u32 size = patch_data_size(data);
      u32 crc = mc_crc(data + PATCH_HEADER_SIZE, size);
      memcpy(data, &magic, 4);
      memcpy(data + 4, &crc, 4);
      memcpy(data + 0xc, &size, 4);
      ok = write_extra_file(path, data, size + PATCH_HEADER_SIZE);
    } break;
    case ExtraOpKind::SAVE_GHOST: {
      auto file = read_extra_file(path);
      file.resize(GHOST_FILE_SIZE);
      ok = extra_op.index < GHOST_FILE_SIZE / GHOST_SIZE;
      if (ok) {
        memcpy(file.data() + extra_op.index * GHOST_SIZE, data, GHOST_SIZE);
        ok = write_extra_file(path, file.data(), file.size());
      }
    } break;
    case ExtraOpKind::LOAD_COMMON: {
      auto file = read_extra_file(path);
      memset(data, 0, COMMON_SIZE);
      if (file.empty()) {
        u32 crc = mc_crc(data + 0xc, COMMON_SIZE - 0xc);
        memcpy(data, &magic, 4);
        memcpy(data + 4, &crc, 4);
      } else {
        memcpy(data, file.data(), std::min<size_t>(file.size(), COMMON_SIZE));
        u32 file_magic, file_crc;
        memcpy(&file_magic, data, 4);
        memcpy(&file_crc, data + 4, 4);
        valid = file_magic == magic && file_crc == mc_crc(data + 0xc, COMMON_SIZE - 0xc);
      }
    } break;
    case ExtraOpKind::LOAD_PATCH: {
      auto file = read_extra_file(path);
      memset(data, 0, PATCH_HEADER_SIZE);
      if (file.size() < (size_t)PATCH_HEADER_SIZE) {
        memcpy(data, &magic, 4);
      } else {
        memcpy(data, file.data(),
               std::min<size_t>(file.size(), PATCH_HEADER_SIZE + PATCH_MAX_DATA_SIZE));
        u32 version;
        memcpy(&version, data + 8, 4);
        u32 size = patch_data_size(data);
        if (version == 0 || size + PATCH_HEADER_SIZE > file.size()) {
          size = 0;
        }
        memcpy(data + 0xc, &size, 4);
        u32 file_magic, file_crc;
        memcpy(&file_magic, data, 4);
        memcpy(&file_crc, data + 4, 4);
        valid = file_magic == magic && file_crc == mc_crc(data + PATCH_HEADER_SIZE, size);
      }
    } break;
    case ExtraOpKind::LOAD_GHOST: {
      auto file = read_extra_file(path);
      file.resize(GHOST_FILE_SIZE);
      ok = extra_op.index < GHOST_FILE_SIZE / GHOST_SIZE;
      if (ok) {
        memcpy(data, file.data() + extra_op.index * GHOST_SIZE, GHOST_SIZE);
      }
    } break;
    default:
      ASSERT(false);
  }

  bool is_save = extra_op.kind == ExtraOpKind::SAVE_COMMON ||
                 extra_op.kind == ExtraOpKind::SAVE_PATCH ||
                 extra_op.kind == ExtraOpKind::SAVE_GHOST;
  extra_op.kind = ExtraOpKind::NO_OP;
  if (!ok) {
    extra_op.result = is_save ? McStatusCode::WRITE_ERROR : McStatusCode::INTERNAL_ERROR;
  } else {
    extra_op.result = valid ? McStatusCode::OK : McStatusCode::READ_ERROR;
  }
}

u64 start_extra_op(ExtraOpKind kind, s32 index, Ptr<u8> data) {
  u64 can_add = extra_op.kind == ExtraOpKind::NO_OP && !common_op_busy();
  if (can_add) {
    extra_op.kind = kind;
    extra_op.result = McStatusCode::BUSY;
    extra_op.index = index;
    extra_op.data = data;
    extra_op_is_latest = true;
  }
  return can_add;
}

u64 common_op_started(u64 started) {
  if (started) {
    common_op_was_started = true;
    extra_op_is_latest = false;
  }
  return started;
}
}  // namespace

void kmemcard_init_globals() {
  extra_op = {};
  extra_op_is_latest = false;
  common_op_was_started = false;
}

void MC_run() {
  ::MC_run();
  if (extra_op.kind != ExtraOpKind::NO_OP) {
    pc_extra_file_synch();
  }
}

u32 MC_check_result() {
  return extra_op_is_latest ? (u32)extra_op.result : ::MC_check_result();
}

u64 MC_format(s32 card_idx) {
  return extra_op.kind == ExtraOpKind::NO_OP && common_op_started(::MC_format(card_idx));
}

u64 MC_unformat(s32 card_idx) {
  return extra_op.kind == ExtraOpKind::NO_OP && common_op_started(::MC_unformat(card_idx));
}

u64 MC_createfile(s32 param, Ptr<u8> data) {
  return extra_op.kind == ExtraOpKind::NO_OP && common_op_started(::MC_createfile(param, data));
}

u64 MC_save(s32 card_idx, s32 file_idx, Ptr<u8> save_data, Ptr<u8> save_summary_data) {
  return extra_op.kind == ExtraOpKind::NO_OP &&
         common_op_started(::MC_save(card_idx, file_idx, save_data, save_summary_data));
}

u64 MC_load(s32 card_idx, s32 file_idx, Ptr<u8> data) {
  return extra_op.kind == ExtraOpKind::NO_OP &&
         common_op_started(::MC_load(card_idx, file_idx, data));
}

u64 MC_save_common(s32 /*card_idx*/, Ptr<u8> data) {
  return start_extra_op(ExtraOpKind::SAVE_COMMON, 0, data);
}

u64 MC_save_patch(s32 /*card_idx*/, Ptr<u8> data) {
  return start_extra_op(ExtraOpKind::SAVE_PATCH, 0, data);
}

u64 MC_save_ghost(s32 /*card_idx*/, s32 ghost_idx, Ptr<u8> data) {
  return start_extra_op(ExtraOpKind::SAVE_GHOST, ghost_idx, data);
}

u64 MC_load_common(s32 /*card_idx*/, Ptr<u8> data) {
  return start_extra_op(ExtraOpKind::LOAD_COMMON, 0, data);
}

u64 MC_load_patch(s32 /*card_idx*/, Ptr<u8> data) {
  return start_extra_op(ExtraOpKind::LOAD_PATCH, 0, data);
}

u64 MC_load_ghost(s32 /*card_idx*/, s32 ghost_idx, Ptr<u8> data) {
  return start_extra_op(ExtraOpKind::LOAD_GHOST, ghost_idx, data);
}
}  // namespace jakx
