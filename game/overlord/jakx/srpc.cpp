#include "srpc.h"

#include "common/util/Assert.h"

#include "game/overlord/jakx/iso.h"
#include "game/overlord/jakx/iso_api.h"
#include "game/overlord/jakx/overlord.h"
#include "game/overlord/jakx/rpc_interface.h"
#include "game/overlord/jakx/sbank.h"
#include "game/overlord/jakx/soundcommon.h"
#include "game/overlord/jakx/spustreams.h"
#include "game/overlord/jakx/ssound.h"
#include "game/overlord/jakx/vag.h"
#include "game/overlord/jakx/vblank_handler.h"
#include "game/sce/iop.h"
#include "game/sound/sndshim.h"

namespace jakx {

using namespace iop;

// This file has two RPCs: PLAYER and LOADER
// Generally, PLAYER receives commands to play/pause sound effects or streams, which complete
// quickly.

// LOADER will load soundbanks, and can take some time to complete - likely why it is moved
// into its own RPC, to avoid having soundbank loads block playback of other sounds.

constexpr int kPlayerBufSize = 0x50 * 128;
static uint8_t s_anRPC_PlayerBuf[kPlayerBufSize];

constexpr int kLoaderBufSize = 0x50;
static uint8_t s_anRPC_LoaderBuf[kLoaderBufSize];

constexpr u32 kNumLanguages = 12;
static const char* languages[kNumLanguages] = {"ENG", "FRE", "GER", "SPA", "ITA", "COM",
                                               "JAP", "KOR", "RUS", "POR", "DUT", "UKE"};

const char* g_pszLanguage = languages[0];
u8 g_nFPS = 60;
SoundBankInfo* g_LoadingSoundBank = nullptr;

void jakx_overlord_init_globals_srpc() {
  g_nFPS = 60;
  g_LoadingSoundBank = nullptr;
  g_pszLanguage = languages[0];
}

u32 Thread_Player() {
  sceSifQueueData dq;
  sceSifServeData serve;

  CpuDisableIntr();
  sceSifInitRpc(0);
  sceSifSetRpcQueue(&dq, GetThreadId());
  sceSifRegisterRpc(&serve, RpcId::Player, RPC_Player, &s_anRPC_PlayerBuf, kPlayerBufSize, nullptr,
                    nullptr, &dq);

  CpuEnableIntr();
  sceSifRpcLoop(&dq);
  return 0;
}

u32 Thread_Loader() {
  sceSifQueueData dq;
  sceSifServeData serve;

  CpuDisableIntr();
  sceSifInitRpc(0);
  sceSifSetRpcQueue(&dq, GetThreadId());
  sceSifRegisterRpc(&serve, RpcId::Loader, RPC_Loader, &s_anRPC_LoaderBuf, kLoaderBufSize, nullptr,
                    nullptr, &dq);

  CpuEnableIntr();
  sceSifRpcLoop(&dq);
  return 0;
}

void* RPC_Player(unsigned int, void* msg, int size) {
  if (!g_bSoundEnable) {
    return nullptr;
  }

  ovrld_log(LogCategory::PLAYER_RPC, "Got Player RPC with {} cmds", size / kPlayerCommandStride);
  const u8* m_ptr = (const u8*)msg;
  const u8* end = m_ptr + size;

  for (; m_ptr < end; m_ptr += kPlayerCommandStride) {
    switch (((const Rpc_Player_Base_Cmd*)m_ptr)->command) {
      case SoundCommand::PLAY: {
        const auto* cmd = (const Rpc_Player_Play_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[Player RPC] command PLAY {} id {}", cmd->name.data,
                  cmd->sound_id);
        s32 id = cmd->sound_id;
        if (!id) {
          break;
        }
        auto* sound = LookupSound(id);
        if (sound) {
          sound->params = cmd->params;
          UpdateVolume(sound);
          if (sound->params.mask & SoundMask::PITCH) {
            snd_SetSoundPitchModifier(sound->sound_handle, sound->params.pitch_mod);
          }
          if (sound->params.mask & SoundMask::BEND) {
            snd_SetSoundPitchBend(sound->sound_handle, sound->params.bend);
          }
          break;
        }
        sound = AllocateSound();
        if (!sound) {
          break;
        }
        strcpy_toupper(sound->name.data, cmd->name.data);
        sound->params = cmd->params;
        sound->auto_time = 0;
        auto handle = snd_PlaySoundByNameVolPanPMPB(0, 0, sound->name.data, sound->params.volume,
                                                    sound->params.pan, sound->params.pitch_mod,
                                                    sound->params.bend);
        sound->sound_handle = handle;
        if (handle) {
          sound->id = id;
        }
      } break;
      case SoundCommand::PAUSE_SOUND: {
        const auto* cmd = (const Rpc_Player_Sound_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Player] Pause Sound ID {}", cmd->sound_id);
        if (cmd->sound_id) {
          auto* sound = LookupSound(cmd->sound_id);
          if (sound) {
            snd_PauseSound(sound->sound_handle);
          } else {
            auto* vag = FindVagStreamId(cmd->sound_id);
            if (vag) {
              PauseVAG(vag);
            }
          }
        }
      } break;
      case SoundCommand::STOP_SOUND: {
        const auto* cmd = (const Rpc_Player_Sound_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Player] stop Sound ID {}", cmd->sound_id);
        if (cmd->sound_id) {
          auto* sound = LookupSound(cmd->sound_id);
          if (sound) {
            snd_StopSound(sound->sound_handle);
          } else {
            auto* vag = FindVagStreamId(cmd->sound_id);
            if (vag) {
              StopVagStream(vag);
            }
          }
        }
      } break;
      case SoundCommand::CONTINUE_SOUND: {
        const auto* cmd = (const Rpc_Player_Sound_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Player] continue Sound ID {}", cmd->sound_id);
        if (cmd->sound_id) {
          auto* sound = LookupSound(cmd->sound_id);
          if (sound) {
            snd_ContinueSound(sound->sound_handle);
          } else {
            auto* vag = FindVagStreamId(cmd->sound_id);
            if (vag) {
              UnPauseVAG(vag);
            }
          }
        }
      } break;
      case SoundCommand::SET_PARAM: {
        const auto* cmd = (const Rpc_Player_Set_Param_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Player] SET_PARAM Sound ID {}", cmd->sound_id);
        if (!cmd->sound_id) {
          break;
        }
        const auto& params = cmd->params;
        u8 mask = params.mask;
        auto* sound = LookupSound(cmd->sound_id);
        if (sound) {
          bool automatic = mask & SoundMask::AUTO;
          if (automatic) {
            sound->new_volume = params.volume;
            sound->auto_time = cmd->auto_time;
          } else {
            sound->params.volume = params.volume;
            sound->params.pan = params.pan;
          }
          UpdateVolume(sound);
          if (mask & SoundMask::PITCH) {
            sound->params.pitch_mod = params.pitch_mod;
            if (automatic) {
              snd_AutoPitch(sound->sound_handle, params.pitch_mod, cmd->auto_time, cmd->auto_from);
            } else {
              snd_SetSoundPitchModifier(sound->sound_handle, params.pitch_mod);
            }
          }
          if (mask & SoundMask::BEND) {
            sound->params.bend = params.bend;
            if (automatic) {
              snd_AutoPitchBend(sound->sound_handle, params.bend, cmd->auto_time, cmd->auto_from);
            } else {
              snd_SetSoundPitchBend(sound->sound_handle, params.bend);
            }
          }
          sound->params.group = params.group;
        } else {
          auto* vag = FindVagStreamId(cmd->sound_id);
          if (vag) {
            if (mask & SoundMask::PITCH) {
              SetVAGStreamPitch(cmd->sound_id, params.pitch_mod);
            }
            vag->play_group = params.group;
            vag->play_volume = params.volume;
            vag->pan = params.pan;
            if (!(mask & SoundMask::NO_PAN)) {
              vag->use_pan = 1;
            }
          }
        }
      } break;
      case SoundCommand::SET_MASTER_VOLUME: {
        const auto* cmd = (const Rpc_Player_Set_Master_Volume_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Player] Set Master Volume to {}", cmd->volume);
        for (int i = 0; i < 17; i++) {
          if (cmd->group & (1 << i)) {
            g_anMasterVolume[i] = cmd->volume;
            snd_SetMasterVolume(i, cmd->volume);
            SetAllVagsVol(i);
          }
        }
      } break;
      case SoundCommand::PAUSE_GROUP: {
        const auto* cmd = (const Rpc_Player_Group_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Player] Pause groups 0b{:b}", cmd->group);
        snd_PauseAllSoundsInGroup(cmd->group);
        if (cmd->group & 4) {
          PauseVAGStreams();
        }
        if (cmd->group & 2) {
          g_bMusicPause = true;
        }
      } break;
      case SoundCommand::STOP_GROUP: {
        const auto* cmd = (const Rpc_Player_Group_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Player] Stop groups 0b{:b}", cmd->group);
        KillSoundsInGroup(cmd->group);
      } break;
      case SoundCommand::CONTINUE_GROUP: {
        const auto* cmd = (const Rpc_Player_Group_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Player] Continue groups 0b{:b}", cmd->group);
        snd_ContinueAllSoundsInGroup(cmd->group);
        if (cmd->group & 4) {
          UnpauseVAGStreams();
        }
        if (cmd->group & 2) {
          g_bMusicPause = false;
        }
      } break;
      case SoundCommand::SET_REVERB: {
        ovrld_log(LogCategory::WARN, "[RPC Player] Unimplemented set reverb.");
      } break;
      case SoundCommand::SHUTDOWN: {
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Player] Shutdown!");
        WaitSema(g_n989Semaphore);
        if (g_bSoundEnable) {
          g_bSoundEnable = false;
          snd_StopSoundSystem();
        }
        SignalSema(g_n989Semaphore);
      } break;
      case SoundCommand::SET_FPS: {
        const auto* cmd = (const Rpc_Player_Set_Fps_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Player] set fps {}", (int)cmd->fps);
        g_nFPS = cmd->fps;
      } break;
      case SoundCommand::CANCEL_DGO: {
        const auto* cmd = (const Rpc_Player_Cancel_Dgo_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Player] cancel dgo {}", cmd->id);
        CancelDGONoSync(cmd->id);
      } break;
      case SoundCommand::SET_GLOBALS: {
        const auto* cmd = (const Rpc_Player_Set_Globals_Cmd*)m_ptr;
        g_CameraInvert = cmd->cam_inverted != 0;
        g_nMusicPitchMod = cmd->music_pitch_mod;
      } break;
      default:
        ovrld_log(LogCategory::WARN, "[RPC Player] Unsupported Player {}",
                  (int)((const Rpc_Player_Base_Cmd*)m_ptr)->command);
        ASSERT_NOT_REACHED();
    }
  }

  return nullptr;
}

void* RPC_Loader(unsigned int, void* msg, int size) {
  if (!g_bSoundEnable) {
    return nullptr;
  }

  // const auto* cmd = (RPC_Player_Cmd*)msg;
  ovrld_log(LogCategory::PLAYER_RPC, "[RPC Loader] Got Loader RPC with {} cmds",
            size / kLoaderCommandStride);
  u8* m_ptr = (u8*)msg;
  const u8* end = m_ptr + size;

  for (; m_ptr < end; m_ptr += kLoaderCommandStride) {
    switch (((const Rpc_Player_Base_Cmd*)m_ptr)->command) {
      case SoundCommand::LOAD_BANK: {
        auto* cmd = (const Rpc_Loader_Load_Bank_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Loader] Got sound bank load command: {}",
                  cmd->bank_name.data);
        auto* slot = LookupBank(cmd->mode);
        if (slot && !slot->in_use) {
          auto* info = AllocateBank(cmd->mode);
          if (info) {
            strncpyz(info->m_name1, cmd->bank_name.data, 0x10);
            info->in_use = 1;
            info->unk0 = 0;
            g_LoadingSoundBank = info;
            if (LoadSoundBankToIOP(cmd->bank_name.data, info, cmd->priority) == 0) {
              info->loaded = 1;
            } else {
              info->loaded = 0;
              info->in_use = 0;
            }
            g_LoadingSoundBank = nullptr;
          }
        }
      } break;
      case SoundCommand::LOAD_MUSIC: {
        auto* cmd = (const Rpc_Loader_Bank_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Loader] Got music load command: {}",
                  cmd->bank_name.data);

        // lock
        u32 wait_status = 1;
        while (wait_status) {
          wait_status = WaitSema(g_nMusicSemaphore);
        }

        // set music name
        if ((cmd->bank_name).data[0] == 0) {
          g_szTargetMusicName[0] = 0;
          g_szTargetMusicName[1] = 0;
        } else {
          strcpy(g_szTargetMusicName, cmd->bank_name.data);
        }

        // release
        SignalSema(g_nMusicSemaphore);
      } break;

      case SoundCommand::UNLOAD_BANK: {
        auto* cmd = (const Rpc_Loader_Unload_Bank_Cmd*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Loader] Got bank unload command: mode {}",
                  cmd->mode);
        SoundBankInfo* ifno = LookupBank(cmd->mode);
        if (ifno && ifno->in_use) {
          auto snd_handle = ifno->snd_handle;
          ifno->snd_handle = nullptr;
          if (ifno->unk0 == 0) {
            ifno->in_use = 0;
          }
          ifno->mode = 0;
          ifno->loaded = 0;
          snd_UnloadBank(snd_handle);
          snd_ResolveBankXREFS();
        }
      } break;

      case SoundCommand::GET_IRX_VERSION: {
        auto* cmd = (Rpc_Loader_Get_Irx_Version*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Loader] Got IRX version command");
        g_nInfoEE = cmd->ee_addr;
        cmd->major = 4;
        cmd->minor = 0;
        return cmd;
      } break;

      case SoundCommand::SET_LANGUAGE: {
        auto* cmd = (Rpc_Loader_Set_Language*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Loader] Got set language command {}", cmd->lang);
        ASSERT(cmd->lang < kNumLanguages);
        g_pszLanguage = languages[cmd->lang];
      } break;

      case SoundCommand::UNLOAD_MUSIC: {
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Loader] Got unload music command");

        // lock
        u32 wait_status = 1;
        while (wait_status) {
          wait_status = WaitSema(g_nMusicSemaphore);
        }

        // set music name
        g_szTargetMusicName[0] = 0;
        g_szTargetMusicName[1] = 0;

        // release
        SignalSema(g_nMusicSemaphore);
      } break;

      case SoundCommand::SET_STEREO_MODE: {
        auto* cmd = (Rpc_Loader_Set_Stereo_Mode*)m_ptr;
        ovrld_log(LogCategory::PLAYER_RPC, "[RPC Loader] Got set stereo command {}", cmd->mode);

        switch (cmd->mode) {
          case 0:
            SetPlaybackMode(1);
            break;
          case 1:
            SetPlaybackMode(2);
            break;
          case 2:
            SetPlaybackMode(0);
            break;
          default:
            ASSERT_NOT_REACHED();
        }
      } break;

      // added
      case SoundCommand::LIST_SOUNDS: {
        PrintBanks();
        PrintSounds();
      } break;

      default:
        ovrld_log(LogCategory::WARN, "[RPC Loader] Unsupported Loader {}",
                  (int)((const Rpc_Player_Base_Cmd*)m_ptr)->command);
        ASSERT_NOT_REACHED();
        break;
    }
  }
  return nullptr;
}

void SetVagStreamName(ISO_VAGCommand* cmd, int len) {
  ASSERT(cmd);
  char* dest = nullptr;
  if (cmd->music_flag) {
    if (!cmd->flags.stereo_secondary) {
      dest = g_SRPCSoundIOPInfo.music_name;
    }
  } else if (cmd->info_idx < 4) {
    dest = g_SRPCSoundIOPInfo.stream_name[cmd->info_idx].chars;
  }
  if (!dest) {
    return;
  }
  if (!len) {
    dest[0] = 0;
  } else {
    strncpy(dest, cmd->name, 0x30);
  }
}

}  // namespace jakx