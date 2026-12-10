#include "sbank.h"

#include "common/util/Assert.h"

#include "game/overlord/jakx/overlord.h"

namespace jakx {

constexpr int kNumBanks = 8;
SoundBankInfo* gBanks[kNumBanks];

SoundBankInfo gCommonBank;
SoundBankInfo gLevelBank;
SoundBankInfo gBankA, gBankB, gBankC, gBankD, gBankE, gBankF;

void jakx_overlord_init_globals_sbank() {
  gBanks[0] = &gCommonBank;
  gBanks[1] = &gLevelBank;
  gBanks[2] = &gBankA;
  gBanks[3] = &gBankB;
  gBanks[4] = &gBankC;
  gBanks[5] = &gBankD;
  gBanks[6] = &gBankE;
  gBanks[7] = &gBankF;
}

// added
void PrintBanks() {
  printf("Loaded Banks\n");
  for (int i = 0; i < kNumBanks; i++) {
    printf(" [%d] %s %s (%d/%d)\n", i, gBanks[i]->m_name1, gBanks[i]->m_name2, gBanks[i]->in_use,
           gBanks[i]->loaded);
  }
}

void InitBanks() {
  struct Slot {
    const char* name;
    int spu_loc;
    int spu_size;
  };
  constexpr Slot SLOTS[kNumBanks] = {
      {"common", 0x20000, 0x125700}, {"level", 0x145700, 0x64000}, {"a", 0x1a9700, 0x25840},
      {"b", 0x1cef40, 0x9fc0},       {"c", 0x1d8f00, 0x9fc0},      {"d", 0x1e2ec0, 0x9fc0},
      {"e", 0x5040, 0x9fc0},         {"f", 0xf000, 0x9fc0},
  };
  for (int i = 0; i < kNumBanks; i++) {
    auto* bank = gBanks[i];
    bank->in_use = 0;
    bank->snd_handle = nullptr;
    bank->loaded = false;
    bank->idx = i;
    bank->unk0 = 0;
    strncpyz(bank->m_name2, SLOTS[i].name, 0x10);
    bank->m_nSpuMemLoc = SLOTS[i].spu_loc;
    bank->m_nSpuMemSize = SLOTS[i].spu_size;
  }
}

enum BankMode : u32 {
  COMMON = 2,
  FULL = 4,
  HIGH_A = 10,
  MID_A = 11,
  MID_B = 12,
  LOW_B = 13,
  LOW_C = 14,
  LOW_D = 15,
  LOW_E = 16,
  LOW_F = 17,
};

SoundBankInfo* AllocateBank(u32 mode) {
  auto* a = gBanks[2];
  auto* b = gBanks[3];
  SoundBankInfo* bank = nullptr;
  switch (mode) {
    case HIGH_A:
      if (a->in_use || (b->in_use && b->mode == MID_B)) {
        return nullptr;
      }
      bank = a;
      bank->m_nSpuMemLoc = 0x1a9700;
      bank->m_nSpuMemSize = 0x25840;
      break;
    case MID_A:
      if (a->in_use || (b->in_use && b->mode == LOW_B)) {
        return nullptr;
      }
      bank = a;
      bank->m_nSpuMemLoc = 0x1a9700;
      bank->m_nSpuMemSize = 0x17c00;
      break;
    case MID_B:
      if (b->in_use || (a->in_use && a->mode == HIGH_A)) {
        return nullptr;
      }
      bank = b;
      bank->m_nSpuMemLoc = 0x1c1300;
      bank->m_nSpuMemSize = 0x17c00;
      break;
    case LOW_B:
      if (b->in_use || (a->in_use && a->mode == MID_A)) {
        return nullptr;
      }
      bank = b;
      bank->m_nSpuMemLoc = 0x1cef40;
      bank->m_nSpuMemSize = 0x9fc0;
      break;
    default:
      bank = LookupBank(mode);
      if (!bank || bank->in_use) {
        return nullptr;
      }
      break;
  }
  bank->mode = mode;
  bank->snd_handle = nullptr;
  bank->unk0 = 0;
  return bank;
}

SoundBankInfo* LookupBank(u32 mode) {
  switch (mode) {
    case COMMON:
      return gBanks[0];
    case FULL:
      return gBanks[1];
    case HIGH_A:
    case MID_A:
      return gBanks[2];
    case MID_B:
    case LOW_B:
      return gBanks[3];
    case LOW_C:
      return gBanks[4];
    case LOW_D:
      return gBanks[5];
    case LOW_E:
      return gBanks[6];
    case LOW_F:
      return gBanks[7];
    default:
      return nullptr;
  }
}

}  // namespace jakx