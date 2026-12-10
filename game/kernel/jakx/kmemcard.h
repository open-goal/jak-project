#pragma once

#include "common/common_types.h"

#include "game/kernel/common/Ptr.h"

namespace jakx {
void kmemcard_init_globals();
void MC_run();
u32 MC_check_result();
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
}  // namespace jakx
