#pragma once

#include <cstddef>

#include "common/common_types.h"

/*!
 * This file has structs that are shared between GOAL and Overlord.
 * The memory layout of these structs should not be changed.
 */

namespace jakx {

struct SoundStreamName {
  char chars[48];
};

// vblank message

struct SoundIOPInfo {
  u32 freemem;                     // 0
  u32 freemem2;                    // 4
  u32 nocd;                        // 8
  u32 dirtycd;                     // 12
  u8 chinfo[48];                   // 16
  u32 id_info[48];                 // 64
  s32 pad0[2];                     // 256
  u32 music_position;              // 264
  u32 music_status;                // 268
  char music_name[48];             // 272
  u32 stream_position[4];          // 320
  u32 stream_status[4];            // 336
  SoundStreamName stream_name[4];  // 352
  u32 stream_id[4];                // 544
  char sound_bank0[16];            // 560
  char sound_bank1[16];
  char sound_bank2[16];
  char sound_bank3[16];
  char sound_bank4[16];
  char sound_bank5[16];
  char sound_bank6[16];
  char sound_bank7[16];
  s32 pad1[4];  // 688
};
static_assert(offsetof(SoundIOPInfo, stream_position) == 320);
static_assert(offsetof(SoundIOPInfo, stream_name) == 352);
static_assert(offsetof(SoundIOPInfo, stream_id) == 544);
static_assert(offsetof(SoundIOPInfo, sound_bank0) == 560);
static_assert(sizeof(SoundIOPInfo) == 0x2c0);

// static_assert(sizeof(SoundIOPInfo) == 288);

// Common

enum RpcId {
  Player = 0xfab0,    // sound effects playback
  Loader = 0xfab1,    // sound effects loading.
  LoadToEE = 0xfab2,  // was ramdisk, now just a simple way to load a file to EE memory.
  DGO = 0xfab3,       // level/engine .DGO loading
  STR = 0xfab4,       // loading .str files of animations or other streamed data
  PLAY = 0xfab5,      // playing and queueing vag streams
};

// RAMDISK RPC (renamed to LoadToEE for jak 3, kinda)
struct RpcLoadToEEMsg {
  u32 unk;
  u32 addr;
  u32 unk2;
  u32 length;
  char name[16];
};
static_assert(sizeof(RpcLoadToEEMsg) == 32);

enum LoadToEEFno {
  LOAD_FILE = 4,
};

// DGO RPC

struct alignas(16) RPC_Dgo_Cmd {
  uint16_t rsvd;
  uint16_t status;
  uint32_t buffer1;
  uint32_t buffer2;
  uint32_t buffer_heap_top;
  char name[16];
  int32_t cgo_id;
  uint8_t pad[28];
};
static_assert(sizeof(RPC_Dgo_Cmd) == 0x40);

enum DgoFno {
  LOAD = 0,
  LOAD_NEXT = 1,
  CANCEL = 2,
};

// STR RPC
struct RPC_Str_Cmd {
  u16 rsvd;
  u16 result;  // 2
  u32 address;
  s32 section;  // 8
  u32 maxlen;
  u32 dummy[4];
  char basename[48];  // 32
};

// PLAYER/LOADER RPCS

struct RPC_Play_Cmd {
  u16 rsvd;
  u16 result;
  u32 address;
  u32 section;
  u32 maxlen;
  u32 id[4];
  SoundStreamName names[4];
  u32 pad[8];
};

struct SoundName {
  char data[16];
};

enum class SoundCommand : u16 {
  LOAD_BANK = 0,
  UNLOAD_BANK = 1,
  LOAD_MUSIC = 2,
  UNLOAD_MUSIC = 3,
  PLAY = 4,
  PAUSE_SOUND = 5,
  STOP_SOUND = 6,
  CONTINUE_SOUND = 7,
  SET_PARAM = 8,
  SET_MASTER_VOLUME = 9,
  PAUSE_GROUP = 10,
  STOP_GROUP = 11,
  CONTINUE_GROUP = 12,
  GET_IRX_VERSION = 13,
  SET_LANGUAGE = 14,
  SET_REVERB = 15,
  SHUTDOWN = 16,
  LIST_SOUNDS = 17,
  SET_FPS = 18,
  IOP_MEM = 19,
  CANCEL_DGO = 20,
  SET_STEREO_MODE = 21,
  SET_GLOBALS = 22
};

struct SoundPlayParams {
  u8 mask;
  u8 group;
  s16 volume;
  s16 pitch_mod;
  s16 bend;
  s16 pan;
};
static_assert(sizeof(SoundPlayParams) == 10);

enum SoundMask : u8 {
  PITCH = 1,
  BEND = 2,
  AUTO = 4,
  SMOOTH = 8,
  NO_PAN = 0x10,
};

struct Rpc_Player_Base_Cmd {
  u16 rsvd1 = 0;
  SoundCommand command;
};
static_assert(sizeof(Rpc_Player_Base_Cmd) == 4);

struct Rpc_Player_Sound_Cmd : public Rpc_Player_Base_Cmd {
  s32 sound_id = 0;
};
static_assert(sizeof(Rpc_Player_Sound_Cmd) == 8);

struct Rpc_Player_Group_Cmd : public Rpc_Player_Base_Cmd {
  u32 group = 0;
};
static_assert(sizeof(Rpc_Player_Group_Cmd) == 8);

struct Rpc_Player_Play_Cmd : public Rpc_Player_Sound_Cmd {
  s32 pad[2];
  SoundName name;
  SoundPlayParams params;
};
static_assert(sizeof(Rpc_Player_Play_Cmd) == 0x2c);

struct Rpc_Player_Set_Param_Cmd : public Rpc_Player_Sound_Cmd {
  s32 pad[2];
  SoundPlayParams params;
  s32 auto_time;
  s32 auto_from;
};
static_assert(sizeof(Rpc_Player_Set_Param_Cmd) == 0x24);

struct Rpc_Player_Set_Master_Volume_Cmd : public Rpc_Player_Group_Cmd {
  s32 volume;
};
static_assert(sizeof(Rpc_Player_Set_Master_Volume_Cmd) == 12);

struct Rpc_Player_Set_Reverb_Cmd : public Rpc_Player_Base_Cmd {
  u8 core;
  s32 reverb;
  u32 left;
  u32 right;
};
static_assert(sizeof(Rpc_Player_Set_Reverb_Cmd) == 0x14);

struct Rpc_Player_Set_Fps_Cmd : public Rpc_Player_Base_Cmd {
  u8 fps;
  u8 pad;
};
static_assert(sizeof(Rpc_Player_Set_Fps_Cmd) == 5 + 1);

struct Rpc_Player_Set_Globals_Cmd : public Rpc_Player_Base_Cmd {
  u8 cam_inverted;
  s16 music_pitch_mod;
};
static_assert(sizeof(Rpc_Player_Set_Globals_Cmd) == 8);

struct Rpc_Player_Cancel_Dgo_Cmd : public Rpc_Player_Group_Cmd {
  u32 id;
};
static_assert(sizeof(Rpc_Player_Cancel_Dgo_Cmd) == 12);

struct Rpc_Loader_Bank_Cmd : public Rpc_Player_Base_Cmd {
  u32 pad[3];
  SoundName bank_name;
};
static_assert(sizeof(Rpc_Loader_Bank_Cmd) == 32);

struct Rpc_Loader_Load_Bank_Cmd : public Rpc_Loader_Bank_Cmd {
  u32 ee_addr;
  u32 mode;
  u32 priority;
};
static_assert(sizeof(Rpc_Loader_Load_Bank_Cmd) == 0x2c);

struct Rpc_Loader_Unload_Bank_Cmd : public Rpc_Player_Base_Cmd {
  u32 mode;
};
static_assert(sizeof(Rpc_Loader_Unload_Bank_Cmd) == 8);

struct Rpc_Loader_Get_Irx_Version : public Rpc_Player_Base_Cmd {
  u32 major;
  u32 minor;
  u32 ee_addr;
};
static_assert(sizeof(Rpc_Loader_Get_Irx_Version) == 16);

struct Rpc_Loader_Set_Language : public Rpc_Player_Base_Cmd {
  u32 lang;
};
static_assert(sizeof(Rpc_Loader_Set_Language) == 8);

struct Rpc_Loader_Set_Stereo_Mode : public Rpc_Player_Base_Cmd {
  s32 mode;
};
static_assert(sizeof(Rpc_Loader_Set_Stereo_Mode) == 8);

constexpr int kPlayerCommandStride = 0x30;
constexpr int kLoaderCommandStride = 0x30;

}  // namespace jakx