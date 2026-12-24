#pragma once

#include "common/common_types.h"

#include "game/kernel/common/Ptr.h"

namespace jakx {
constexpr u64 MC_SECRET_JAK1 = 1 << 0;
constexpr u64 MC_SECRET_JAK2 = 1 << 1;
constexpr u64 MC_SECRET_JAK3 = 1 << 2;
constexpr u64 MC_SECRET_RATCHET = 1 << 3;
constexpr u64 MC_SECRETS_ALL_JAK = MC_SECRET_JAK1 | MC_SECRET_JAK2 | MC_SECRET_JAK3;

constexpr s32 MC_NUM_SLOTS = 4;
constexpr s32 MC_SUMMARY_SIZE = 0x60;

struct McFileInfo {
  u32 present;
  u8 summary[MC_SUMMARY_SIZE];
};

struct McSlotInfo {
  u32 handle;
  u32 known;
  u32 formatted;
  u32 inited;
  s32 last_file;
  u32 mem_required;
  u32 mem_actual;
  McFileInfo files[MC_NUM_SLOTS];
};
static_assert(sizeof(McSlotInfo) == 0x1ac, "McSlotInfo size");

void kmemcard_init_globals();
void MC_run();
u32 MC_check_result();
void MC_get_status(s32 card_idx, Ptr<McSlotInfo> info);
u64 MC_format(s32 card_idx);
u64 MC_unformat(s32 card_idx);
u64 MC_createfile(s32 param, Ptr<u8> data);
u64 MC_save(s32 card_idx, s32 file_idx, Ptr<u8> save_data, Ptr<u8> save_summary_data);
u64 MC_load(s32 card_idx, s32 file_idx, Ptr<u8> data);
u64 MC_save_common(s32 card_idx, Ptr<u8> data);
u64 MC_save_patch(s32 card_idx, Ptr<u8> data);
u64 MC_save_ghost(s32 card_idx, s32 ghost_idx, Ptr<u8> data);
u64 MC_load_common(s32 card_idx, Ptr<u8> data);
u64 MC_load_patch(s32 card_idx, Ptr<u8> data);
u64 MC_load_ghost(s32 card_idx, s32 ghost_idx, Ptr<u8> data);
u64 MC_get_secrets();
}  // namespace jakx
