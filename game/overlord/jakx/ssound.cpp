#include "ssound.h"

#include <array>

#include "common/util/Assert.h"

#include "game/overlord/jakx/iso.h"
#include "game/overlord/jakx/overlord.h"
#include "game/overlord/jakx/spustreams.h"
#include "game/overlord/jakx/streamlist.h"
#include "game/overlord/jakx/vag.h"
#include "game/sce/iop.h"
#include "game/sound/sdshim.h"
#include "game/sound/sndshim.h"

namespace jakx {

constexpr int kNumSounds = 0x40;

using namespace iop;
s32 g_n989Semaphore = -1;
bool g_bSoundEnable = true;
u32 g_anStreamVoice[6];
VolumePair g_aPanTable[361];
SoundInfo gSounds[kNumSounds];
bool g_CameraInvert = false;
s32 g_nMusicPitchMod = 0;
u32 gLastTick = 0;

void jakx_overlord_init_globals_ssound() {
  g_bSoundEnable = true;
  g_n989Semaphore = -1;
  for (auto& x : g_anStreamVoice) {
    x = 0;
  }
  for (auto& x : gSounds) {
    x = {};
  }
  g_CameraInvert = false;
  g_nMusicPitchMod = 0;
  gLastTick = 0;
}
void InitSound() {
  for (auto& sound : gSounds) {
    sound.id = 0;
  }

  // changed
  // snd_StartSoundSystemEx(2);
  snd_StartSoundSystem();

  // iVar4 = 5;
  // snd_RegisterIOPMemAllocator(FUN_0000dc7c,FUN_0000de84);
  // snd_LockVoiceAllocatorEx(1,0x12345678);
  //  piVar1 = g_anStreamVoice;
  //  do {
  //    iVar2 = snd_ExternVoiceAlloc(2,0x7f);
  //    iVar4 = iVar4 + -1;
  //    *piVar1 = iVar2 * 2 + ((iVar2 / 6 + (iVar2 >> 0x1f) >> 2) - (iVar2 >> 0x1f)) * -0x2f;
  //    piVar1 = piVar1 + 1;
  //  } while (-1 < iVar4);

  g_anStreamVoice[0] = SD_VOICE(0, 0);
  g_anStreamVoice[1] = SD_VOICE(0, 1);
  g_anStreamVoice[2] = SD_VOICE(0, 2);
  g_anStreamVoice[3] = SD_VOICE(0, 3);
  g_anStreamVoice[4] = SD_VOICE(0, 4);
  g_anStreamVoice[5] = SD_VOICE(0, 5);

  // snd_UnlockVoiceAllocator();
  //  snd_SetMixerMode(0,0);
  //  iVar4 = 0;
  //  do {
  //    iVar2 = iVar4 + 1;
  //    snd_SetGroupVoiceRange(iVar4,6,0x2f);
  //    iVar4 = iVar2;
  //  } while (iVar2 < 0xe);
  //  snd_SetGroupVoiceRange(2,0,5);

  // what is this even doing.
  //  sceSdGetAddr(0x1c00);
  //  sceSdGetAddr(0x1d00);
  //  sceSdGetAddr(0x1c01);
  //  sceSdGetAddr(0x1d01);
  //  CpuSuspendIntr(local_18);
  //  sceSdSetAddr(0,0);
  //  sceSdSetAddr(1,0);
  //  sceSdSetAddr(0,0xff);
  //  sceSdSetAddr(1,0xff);
  //  CpuResumeIntr(local_18[0]);

  //  uVar3 = sceSdGetAddr(0x1c01);
  //  snd_SRAMMarkUsed(uVar3,0x7000);
  //  uVar3 = sceSdGetAddr(0x1c00);
  //  snd_SRAMMarkUsed(uVar3,0x7000);
  //  local_3c = 0x104;
  //  local_36 = 0xa7b;
  //  local_38 = 0xa7b;
  //  g_nCore1ReverbMode = 4;
  //  g_nCore0ReverbMode = 4;
  //  local_34 = 0;
  //  local_30 = 0;
  //  local_40 = 0;
  //  sceSdSetEffectAttr(0, &local_40);
  //  local_40 = 1;
  //  sceSdSetEffectAttr(1, &local_40);
  //  maybe_sceSdSetCoreAttr(2, 1);
  //  maybe_sceSdSetCoreAttr(3, 1);

  // TODO: this is possibly very wrong:
  // g_aPanTable = snd_GetPanTable();
  for (int i = 0; i < 91; i++) {
    s16 opposing_front = static_cast<s16>(((i * 0x33ff) / 90) + 0xc00);

    s16 rear_right = static_cast<s16>(((i * -0x2800) / 90) + 0x3400);
    s16 rear_left = static_cast<s16>(((i * -0xbff) / 90) + 0x3fff);

    g_aPanTable[90 - i].left = 0x3FFF;
    g_aPanTable[180 - i].left = opposing_front;
    g_aPanTable[270 - i].left = rear_right;
    g_aPanTable[360 - i].left = rear_left;

    g_aPanTable[i].right = opposing_front;
    g_aPanTable[90 + i].right = 0x3FFF;
    g_aPanTable[180 + i].right = rear_left;
    g_aPanTable[270 + i].right = rear_right;
  }

  SetPlaybackMode(2);

  SemaParam param;
  param.attr = 1;
  param.init_count = 1;
  param.max_count = 1;
  param.option = 0;
  g_nMusicSemaphore = CreateSema(&param);
  ASSERT(g_nMusicSemaphore >= 0);
  param.attr = 1;
  param.init_count = 1;
  param.max_count = 1;
  param.option = 0;
  g_n989Semaphore = CreateSema(&param);
  ASSERT(g_n989Semaphore >= 0);

  // Init989Plugins();
  // InitStreamLfoHandler();
  // InitVagStreamList((List*)&g_PluginStreamsList, 4, s_plugin_00015918);
  InitVagStreamList(&g_EEStreamsList, 4, "ee");
  InitVagStreamList(&g_EEPlayList, 8, "play");
  InitVagStreamList(&g_RequestedStreamsList, 8, "streams");
  InitVagStreamList(&g_NewStreamsList, 4, "new");
}

void PrintSounds() {
  for (auto& sound : gSounds) {
    printf("SOUND %d %s\n", sound.id, sound.name.data);
    printf(" still playing? %d\n", snd_SoundIsStillPlaying(sound.sound_handle));
  }
}

SoundInfo* LookupSound(int id) {
  if (id == 0) {
    return nullptr;
  }

  for (auto& sound : gSounds) {
    if (sound.id == id) {
      return &sound;
    }
  }

  return nullptr;
}

void KillSoundsInGroup(u32 group) {
  for (auto& sound : gSounds) {
    if (sound.id) {
      s32 handle = snd_SoundIsStillPlaying(sound.sound_handle);
      sound.sound_handle = handle;
      if (handle && (sound.params.group & group)) {
        snd_StopSound(handle);
      }
    }
  }
}

SoundInfo* AllocateSound() {
  for (auto& sound : gSounds) {
    if (!sound.id) {
      return &sound;
    }
  }

  return nullptr;
}

void UpdateAutoVol(SoundInfo* snd, int time) {
  s32 auto_time = snd->auto_time;
  s32 target = snd->new_volume;
  if (time >= auto_time) {
    if (target == -4) {
      snd_StopSound(snd->sound_handle);
      snd->id = 0;
    } else {
      snd->params.volume = target;
    }
    snd->auto_time = 0;
    return;
  }

  s32 vol = snd->params.volume;
  s32 delta = (((target == -4) ? 0 : target) - vol) * time / auto_time;
  s32 new_vol;
  bool overshoot;
  if (delta < 0) {
    new_vol = (s16)(vol + delta);
    overshoot = new_vol < target;
  } else {
    if (delta < 1) {
      delta = 1;
    }
    new_vol = (s16)(vol + delta);
    overshoot = target < new_vol;
  }
  snd->params.volume = overshoot ? target : new_vol;
  snd->auto_time = auto_time - time;

  if (snd->params.volume == 0) {
    snd_StopSound(snd->sound_handle);
  } else {
    snd_SetSoundVolPan(snd->sound_handle, snd->params.volume, snd->params.pan);
  }
}

void UpdateVolume(SoundInfo* sound) {
  auto handle = snd_SoundIsStillPlaying(sound->sound_handle);
  sound->sound_handle = handle;
  if (handle) {
    snd_SetSoundVolPan(handle, sound->params.volume, sound->params.pan);
  }
}

void UpdateSounds(u32* id_info) {
  for (int i = 0; i < 48; i++) {
    id_info[i] = gSounds[i].id;
  }

  auto tick = snd_GetTick();
  int time = tick - gLastTick;
  gLastTick = tick;

  for (auto& sound : gSounds) {
    if (!sound.id) {
      continue;
    }
    sound.sound_handle = snd_SoundIsStillPlaying(sound.sound_handle);
    if (!sound.sound_handle) {
      sound.id = 0;
    } else if (sound.auto_time) {
      UpdateAutoVol(&sound, time);
    }
  }

  for (int i = 0; i < 6; i++) {
    auto* cmd = &g_aVagCmds[i];
    if (cmd->music_flag || !cmd->maybe_sound_handler) {
      SetVAGVol(cmd);
      continue;
    }
    if (cmd->flags.scanned && !cmd->flags.bit8) {
      if (snd_SoundIsStillPlaying(cmd->id)) {
        SetVAGVol(cmd);
      } else if (cmd->flags.bit20) {
        StopVagStream(cmd);
      } else {
        cmd->flags.bit8 = 1;
      }
      continue;
    }
    if (!cmd->flags.bit20) {
      cmd->play_volume = ((u32)cmd->play_volume < 0x11) ? 0 : cmd->play_volume - 0x10;
      SetVAGVol(cmd);
      if (cmd->play_volume) {
        continue;
      }
    }
    StopVagStream(cmd);
  }
}

void SetPlaybackMode(s32 mode) {
  g_nPlaybackMode = mode;
  snd_SetPlayBackMode(mode);
}

}  // namespace jakx