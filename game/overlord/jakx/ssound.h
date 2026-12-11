#pragma once

#include "common/common_types.h"

#include "game/overlord/jakx/rpc_interface.h"

namespace jakx {
void jakx_overlord_init_globals_ssound();
void InitSound();

extern s32 g_n989Semaphore;
extern bool g_bSoundEnable;

struct SoundInfo {
  SoundName name;
  s32 id;
  s32 sound_handle;
  s32 new_volume;
  s32 auto_time;
  SoundPlayParams params;
};

struct VolumePair {
  s16 left;
  s16 right;
};

SoundInfo* LookupSound(s32 id);
SoundInfo* AllocateSound();
void UpdateVolume(SoundInfo* sound);
void UpdateSounds(u32* id_info);
void KillSoundsInGroup(u32 group);
void SetPlaybackMode(s32 mode);
void PrintSounds();

extern u32 g_anStreamVoice[6];
extern VolumePair g_aPanTable[361];
extern bool g_CameraInvert;
extern s32 g_nMusicPitchMod;
}  // namespace jakx