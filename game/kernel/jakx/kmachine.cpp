#include "kmachine.h"

#include <cstring>

#include "common/symbols.h"

#include "game/graphics/gfx.h"
#include "game/graphics/jakx_texture_remap.h"
#include "game/graphics/sceGraphicsInterface.h"
#include "game/kernel/common/fileio.h"
#include "game/kernel/common/kboot.h"
#include "game/kernel/common/kdgo.h"
#include "game/kernel/common/kdsnetm.h"
#include "game/kernel/common/kernel_types.h"
#include "game/kernel/common/klink.h"
#include "game/kernel/common/kmachine.h"
#include "game/kernel/common/kmalloc.h"
#include "game/kernel/common/kprint.h"
#include "game/kernel/common/ksocket.h"
#include "game/kernel/common/ksound.h"
#include "game/kernel/common/memory_layout.h"
#include "game/kernel/jakx/kboot.h"
#include "game/kernel/jakx/kdgo.h"
#include "game/kernel/jakx/klisten.h"
#include "game/kernel/jakx/kmachine_extras.h"
#include "game/kernel/jakx/kmalloc.h"
#include "game/kernel/jakx/kscheme.h"
#include "game/kernel/jakx/ksound.h"
#include "game/sce/deci2.h"
#include "game/sce/libcdvd_ee.h"
#include "game/sce/libdma.h"
#include "game/sce/libgraph.h"
#include "game/sce/sif_ee.h"
#include "game/sce/stubs.h"

namespace jakx {

using namespace ee;

/*!
 * Initialize global variables based on command line parameters. Not called in retail versions,
 * but it is present in the ELF.
 * DONE
 * Modified to use std::string, and removed call to fflush.
 */
void InitParms(int argc, const char* const* argv) {
  // Modified default settings to boot up the game like normal if no arguments are present.
  if (argc == 1) {
    DiskBoot = 1;
    isodrv = fakeiso;
    modsrc = 0;
    reboot_iop = 0;
    DebugSegment = 0;
    MasterDebug = 0;
    DebugSymbols = true;
    // USE_OVERLORD2_W = false;
  }

  for (int i = 1; i < argc; i++) {
    std::string arg = argv[i];
    // DVD Settings
    // ----------------------------

    // the "cd" mode uses the DVD drive for everything. This is how the game runs in retail
    if (arg == "-cd") {
      Msg(6, "dkernel: cd mode\n");
      isodrv = iso_cd;  // use the actual DVD drive for data files
      modsrc = 1;       // use the DVD drive data for IOP modules
      reboot_iop = 1;   // Reboot the IOP (load new IOP runtime)
    }

    if (arg == "-cd-local-overlord") {
      Msg(6, "dkernel: cd local-overlord mode\n");
      // reboot_G_isodrv_G_overlord_S = 1;
      // modsrc_S = 0;
      // fs_S_FS_INITIALIZED_W = 0;
      // isodrv_G_reboot_G = 0;
    }

    // the "cddata" uses the DVD drive for everything but IOP modules.
    if (arg == "-cddata") {
      Msg(6, "dkernel: cddata mode\n");
      isodrv = iso_cd;  // tell IOP to use actual DVD drive for data files
      modsrc = 0;       // don't use DVD drive for IOP modules
      reboot_iop = 0;   // no need to reboot the IOP
    }

    if (arg == "-demo") {
      Msg(6, "dkernel: demo mode\n");
      kstrcpy(DebugBootMessage, "demo");
    }

    // new for jak 2
    if (arg == "-kiosk") {
      Msg(6, "dkernel: kiosk mode\n");
      kstrcpy(DebugBootMessage, "kiosk");
    }

    // new for jak x
    if (arg == "-beta") {
      Msg(6, "dkernel: beta mode\n");
      strcpy(DebugBootMessage, "beta");
    }

    // new for jak 2
    if (arg == "-preview") {
      Msg(6, "dkernel: preview mode\n");
      kstrcpy(DebugBootMessage, "preview");
    }

    // the "deviso" mode is one of two modes for testing without the need for DVDs
    // removed in jak x
    if (arg == "-deviso") {
      Msg(6, "dkernel: deviso mode\n");
      isodrv = deviso;  // IOP deviso mode
      modsrc = 2;       // now 2 for Jak 2
      reboot_iop = 0;
    }

    // the "fakeiso" mode is the other of two modes for testing without the need for DVDs
    if (arg == "-fakeiso") {
      Msg(6, "dkernel: fakeiso mode\n");
      isodrv = fakeiso;  // IOP fakeeiso mode
      modsrc = 0;        // no IOP module loading (there's no DVD to load from!)
      reboot_iop = 0;
    }

    // the "boot" mode is used to set GOAL up for running the game in retail mode
    if (arg == "-boot") {
      Msg(6, "dkernel: boot mode\n");
      MasterDebug = 0;
      DiskBoot = 1;
      DebugSegment = 0;
    }

    // new for jak 2
    if (arg == "-debug-boot") {
      Msg(6, "dkernel: debug-boot mode\n");
      MasterDebug = 0;
      DebugSegment = 1;
      DiskBoot = 1;
    }

    // traditional debug mode
    if (arg == "-debug") {
      Msg(6, "dkernel: debug mode\n");
      MasterDebug = 1;
      DebugSegment = 1;
    }

    // the "debug-mem" mode is used to set up GOAL in debug mode, but not to load debug-segments
    if (arg == "-debug-mem") {
      Msg(6, "dkernel: debug-mem mode\n");
      MasterDebug = 1;
      DebugSegment = 0;
    }

    // TODO - jak x
    /*if (arg == "-overlord") {
      Msg(6, "dkernel: overlord 1 mode\n");
      USE_OVERLORD2_W = false;
    }

    if (arg == "-overlord2") {
      Msg(6, "dkernel: overlord 2 mode\n");
      USE_OVERLORD2_W = true;
    }*/

    if (arg == "-debug-symbols") {
      Msg(6, "dkernel: debug-symbols on\n");
      DebugSymbols = true;
    }

    if (arg == "-no-debug-symbols") {
      Msg(6, "dkernel: debug-symbols off\n");
      DebugSymbols = false;  // Was this intentional?
    }

    // the "-level [level-name]" mode is used to inform the game to boot a specific level
    // the default level is "#f".
    if (arg == "-level" && i + 1 < argc) {
      std::string levelName = argv[++i];
      std::string symbolId = argv[++i];
      Msg(6, "dkernel: level %s %s\n", levelName.c_str(), symbolId.c_str());
      kstrcpy(DebugBootLevel, levelName.c_str());
      ASSERT_NOT_REACHED();  // symbol ID junk
      // DebugBootLevelID = DecodeSymbolId(atoi(argv[2])) + 1;
    }

    // new for jak 2
    if (arg == "-user" && i + 1 < argc) {
      i++;
      std::string userName = argv[i];
      Msg(6, "dkernel: user %s\n", userName.c_str());
      kstrcpy(DebugBootUser, userName.c_str());
    }

    // new for jak 2
    if (arg == "-art" && i + 1 < argc) {
      i++;
      std::string artGroupName = argv[i];
      Msg(6, "dkernel: art-group %s\n", artGroupName.c_str());
      if (strlen(artGroupName.c_str()) != 0) {  // argGroupName.length
        strcpy(DebugBootArtGroup, artGroupName.c_str());
        kstrcpy(DebugBootMessage, "art-group");
      }
    }

    // an added mode to allow booting without a KERNEL.CGO for testing
    if (arg == "-nokernel") {
      Msg(6, "dkernel: no kernel mode\n");
      MasterUseKernel = false;
    }
  }
}

void initializePowerOffHandler_W() {
  POWERING_OFF_W = false;
  // scePowerOffHandler(globalPowerOff_W,0x0);
}

// knet_lg_set_recording_S
// knet_lg_set_playback_S

// void FUN_0027c204_set_smt_in_knet(bool param_1)
// {
//   if (BOOL_002867e2_knet_some_flag != param_1) {
//     BOOL_002867e2_knet_some_flag = param_1;
//     if (LG_AUD_INITIALIZED_W != '\0') {
//       knet_lg_set_recording_S((bool)DAT_002867e9);
//       knet_lg_set_playback_S((bool)BOOL_002867eb_lg_playback_set);
//     }
//     DAT_002867ec = DAT_002833f8;
//   }
//   return;
// }

void IncrementUSBTransferStack() {
  // if(USB_TRANSFER_STACK_CODE == -1){
  // printf("Warning: USB transfer stack overflow\n");
  //}
  // else{
  // USB_TRANSFER_STACK_CODE += 1;
  //}
  // FUN_0027c204_set_smt_in_knet(false);
}

// void cd_dvd_disk_drive_ready(void)
// {
//   //s32 result;
//   s32 diskType;
//   if (cd_S_INITIALIZE_CD_W) {
//     // result = sceCdDiskReady(1);
//     // if (result != SCECdComplete) {
//     //   Msg(6,"dkernel: CD/DVD disk drive not ready; waiting for disk...\n");
//     //   do {
//     //     result = sceCdDiskReady(0);
//     //   } while (result != SCECdComplete);
//     // }
//     //TODO: sceCdGetDiskType seems different in JakX. Probably nothing important.
//     diskType = sceCdGetDiskType();
//     Msg(6,"dkernel: CD/DVD disk drive ready; disk type = %d\n",diskType);
//     return;
//   }
//   return;
// }

// void MakeDriverPath_S(char *outDriverPath_W,char *outDriverPathChild_W,long fromHost,
//                      bool useLocalDnasMc300scee_W)

// {
//   s32 stringLength;
//   char *nextStringPart;
//   char null_chr;

//   if ((outDriverPath_W == (char *)0x0) ||
//      (fromHost, outDriverPathChild_W == (char *)0x0)) {
//     MsgErr("dkernel: MakeDriverPath() error; invalid args\n");
//     if (outDriverPath_W != (char *)0x0) {
//       *outDriverPath_W = '\0';
//     }
//     return;
//   }
//   if (fromHost) {
//     nextStringPart = "host0:";
//   }
//   else {
//     nextStringPart = "cdrom0:";
//   }
//   strcpy(outDriverPath_W,nextStringPart);
//   if (fromHost) {
//     if (useLocalDnasMc300scee_W) {
//       nextStringPart = "/usr/local/dnas/ioprp/mc300scee";
//     }
//     else {
//       nextStringPart = "";
//       //nextStringPart = PTR_s_bin_00283420;
//     }
//   }
//   else {
//     nextStringPart = "";
//     //nextStringPart = PTR_s_\DRIVERS_00283448;
//   }
//   strcat(outDriverPath_W,nextStringPart);
//   stringLength = (s32)strlen(outDriverPath_W);
//   null_chr = outDriverPath_W[stringLength];
//                     /* This is essentially if(true) since at strlen there is a '\0' */
//   if ((null_chr != '/') && (null_chr != '\\')) {
//     outDriverPath_W[stringLength] = '/';
//     stringLength += 1;
//   }
//   strcpy(outDriverPath_W + stringLength,outDriverPathChild_W);
//   if (!fromHost) {
//     strcat(outDriverPath_W + stringLength,";1");
//   }
//   stringLength = strlen(outDriverPath_W);
//                     /* The char array has 1024 bytes, which means the maximum length of the
//                     string
//                        is 1023, with the last character being its null terminator. If we went
//                        beyond this, then we have overwritten our stack variables from the parent
//                        function and have big problems. */
//   if (stringLength < 1024) {
//     convertPathSeparators_W(outDriverPath_W,fromHost_W);
//     return;
//   }
//   MsgErr("dkernel: MakeDriverPath() fatal error; buffer overflow\n");
//   do {
//                     /* WARNING: Do nothing block with infinite loop */
//   } while( true );
// }

void InitIOP() {
  // USB transfer stack function
  IncrementUSBTransferStack();

  if ((modsrc != 0) || (reboot_iop != 0) || (isodrv != 0)) {
    cd_S_INITIALIZE_CD_W = false;
  } else {
    cd_S_INITIALIZE_CD_W = true;
  }

  Msg(6, "dkernel: boot:%d debug:%d mem:%d syms:%d dev:%d mod:%d\n", DiskBoot, MasterDebug,
      DebugSegment, DebugSymbols, isodrv, modsrc);
  sceSifInitRpc(0);
  // IOP_CALLED_W = true;
  InitCD();
  // do{
  //   cd_dvd_disk_drive_ready();
  //   MakeDriverPath_S(out_driver_path, "dnas300.img", isodrv | reboot_G, true);
  //   s32 stringLength = strlen(out_driver_path);
  //   if (0x45 < stringLength) {
  //     printf("dkernel: error; invalid ioprp path; %d chars max\n", 0x45);
  //     FUN_0027C2A4_usb();
  //     return -1;
  //   }
  //   printf("dkernel: Rebooting IOP using \"%s\"...",out_driver_path);
  //   iVar3 = SifIopReboot(out_driver_path);
  //   if (iVar3 == 0) {
  //     cmd = "  Failed, retrying...\n";
  //   }
  //   else {
  //     printf("  Syncing...");
  //     do {
  //       iVar4 = sceSifSyncIop();
  //     } while (iVar4 == 0);
  //     cmd = "  Done.\n";
  //   }
  //   printf(cmd);
  // } while (iVar3 == 0);
  sceSifInitRpc(0);
  // sceSifInitIopHeap();
  // sceSifLoadFileReset();
  sceFsReset();
  InitCD();
  sceCdMmode(0);
  // cd_dvd_disk_drive_ready();
  //  DAT_00284af0_sce_or_sif_or_iop_or_fs_ok_W = true;
  //  iVar3 = sceSifSearchModuleByName("cdvd_ee_driver");
  //  maxLen = iVar3;
  //  if (((searchResult < 0) ||
  //    (maxLen = sceSifStopModule(searchResult,0,(const_char *)0x0,&iStack_30), maxLen < 0)) ||
  //    (maxLen = sceSifUnloadModule(searchResult), maxLen < 0)) {
  //    cmd = "dkernel: unload cdvd_ee_driver failed %d\n";
  //  }
  //  else {
  // DUMPIOPMemStats_Q("Initial IOP mem stats");
  // result = InitUnderlord_S():
  // if(result < 0)goto failedToLoadModule
  // result = underlordRpcCall2_W(s__00282fd8);
  //  if (result == 0) {
  //    s__00282fd8[0xe] = '\0';
  //    memset(s__00282fd8,L'0',0xe);
  //    s__00282fd8[4] = s__00282fd8[4] ^ 0x71; // q
  //    s__00282fd8[5] = s__00282fd8[5] ^ 0x73; // s
  //  }
  //  RUN_AS_DEMO_W = s__00282fd8[4] == 0x54;
  //  do {
  //    iVar3 = loadModuleByString_G_underlordRpcCall3_W(&DAT_00282fe8_arg_for_module,knetSCUS_WS);
  //  // } while (iVar3 == 0);
  //  MakeDriverPath_S(out_driver_path,"overlay.bin",(long)modsrc_S,false);
  //  do {
  //    result = underlordRpcCall0_W(out_driver_path,(uint8_t *)&auStack_1b0);
  //  } while (result < 0);
  //  PTR_DAT_002833f0 = local_1a8;
  //  s32 languageUnits1248[12];
  //  for(int i = 0; i < 3;++i){
  //    languageUnits1248[i * 4] = 1;
  //    languageUnits1248[i * 4 + 1] = 2;
  //    languageUnits1248[i * 4 + 2] = 4;
  //    languageUnits1248[i * 4 + 3] = 8;
  //  }
  //  for(int i = 0; i < 12;++i){
  // MakeVagwadPath_S()
  // result =
  //  if (result == 0) {
  //    AUDIO_LANGUAGE_MASK_G = AUDIO_LANGUAGE_MASK_G | languageUnits1248[i];
  //  }
  // }
  // printf("dkernel: audio language mask = 0x%08x\n",AUDIO_LANGUAGE_MASK_G);
  char overlord_boot_command[256];
  char* cmd = overlord_boot_command;
  kstrcpy(cmd, init_types[(int)isodrv]);
  cmd = cmd + strlen(cmd) + 1;
  // if(false){ //if(RUN_AS_DEMO_W)
  //   if (!strcmp(DebugBootMessage, "demo") || !strcmp(DebugBootMessage, "demo-shared"))
  //     masterConfig.aspect = 1;
  //   else
  //     masterConfig.aspect = 0;
  // T10kConfig_W.field4_0x5 = 0;
  // T10kConfig_W.field5_0x6 = 0;
  // T10kConfig_W.field6_0x7 = 1;
  // T10kConfig_W.field2_0x3 = 1;
  // masterConfig.language = 0;
  // masterConfig.inactive_timeout = 0;
  // masterConfig.volume = 100;
  // T10kConfig_W.aspect_W = (byte)masterConfig.aspect;
  // masterConfig.timeout = 0;
  // T10kConfig_W.field0_0x0 = -0x1e0;
  // T10kConfig_W.field3_0x4 = 1;
  // sceScfSetT10kConfig(&T10kConfig_W);
  //}
  // int dev9Present = 1;
  // result = sceSifLoadModule_Variant
  //                    ("dev9.irx",0,(char *)0x0,(long)(int)&dev9Present,(long)modsrc_S);
  // if (result < 0) goto LAB_failedToLoadModule;
  // DEV9_PRESENT_W = dev9Present != 1;
  // if (DEV9_PRESENT_W) {
  //   cmd = "";
  // }
  // else {
  //   cmd = "not ";
  // }
  // DEV9_PRESENT_PROXY_W = DEV9_PRESENT_W;
  // printf("dkernel: dev9 %spresent\n",cmd);
  //}
  initializePowerOffHandler_W();

  // sceSifLoadModule for "sio2man.irx", "sio2d.irx", "dbcman.irx", "mc2_d.irx", "ds2o_d.irx"
  //"ds2o_d.irx", "libsd.irx", "usbd.irx", "usbkeybd.irx",
  //  "989nsnm.irx" if USE_OVERLORD2 else "989nostr.irx", "lgaud.irx"

  // if(strncmp(DebugBootMessage,"demo",4) == 0), use SCREEN1.DEE
  // switch masterConfig.language - 1:SCREEN1.FRE, 2:SCREEN1.GER, 3: SCREEN1.SPA, 4:SCREEN1.ITA
  // 9: screen1.POR, default SCREEN.EUR
  kstrcpy(cmd, "SCREEN1.USA");
  cmd = cmd + strlen(cmd) + 1;
  int total_len = cmd - overlord_boot_command;
  // TODO: use overlord 2 if USE_OVERLORD2_W is set? Do we need this?
  //  if(USE_OVERLORD2_W){
  //    if (sceSifLoadModule("host0:bin/overlord2.irx", total_len, overlord_boot_command) < 0) {
  //      MsgErr("loading overlord2.irx <3> failed\n");
  //      exit(0);
  //    }
  //  }
  //  else{
  if (sceSifLoadModule("host0:bin/overlord.irx", total_len, overlord_boot_command) < 0) {
    MsgErr("loading overlord.irx <3> failed\n");
    exit(0);
  }
  //}
  int rv = sceMcInit();
  if (rv < 0) {
    MsgErr("MC driver init failed %d\n", rv);
    exit(0);
  }
  printf("InitIOP OK\n");
}

int InitMachine() {
  // uVar2 = FUN_00116ec8(0x10);
  // heap_start = malloc(0x10);

  u32 global_heap_size = GLOBAL_HEAP_END - HEAP_START;
  float size_mb = ((float)global_heap_size) / (float)(1 << 20);
  lg::info("gkernel: global heap 0x{:08x} to 0x{:08x} (size {:.3f} MB)", HEAP_START,
           GLOBAL_HEAP_END, size_mb);
  kinitheap(kglobalheap, Ptr<u8>(HEAP_START), global_heap_size);

  kmemopen_from_c(kglobalheap, "global");
  kmemopen_from_c(kglobalheap, "scheme-globals");

  if (!MasterDebug && !DebugSegment) {
    // if no debug, we make the kheapinfo structure NULL so GOAL knows not to use it.
    // note: either MasterDebug or DebugSegment is enough to give use the debug heap.
    kdebugheap.offset = 0;
  } else {
    kinitheap(kdebugheap, Ptr<u8>(DEBUG_HEAP_START), jakx::DEBUG_HEAP_SIZE);
  }
  init_output();
  InitIOP();
  // sceGsResetPath();
  InitVideo();
  // FlushCache(0);
  // FlushCache(2);
  // sceGsSyncV(0);
  // if (scePadInit(0) != 1) {
  //   MsgErr("dkernel: !init pad\n");
  // }
  if (MasterDebug != 0) {
    InitGoalProto();
  } else {
    ee::sceDeci2Disable();  // added
  }
  printf("InitSound\n");
  InitSound();
  printf("InitRPC\n");
  InitRPC();
  reset_output();
  clear_print();
  auto status = InitHeapAndSymbol();
  if (status >= 0) {
    printf("InitListenerConnect\n");
    InitListenerConnect();
    printf("InitCheckListener\n");
    InitCheckListener();
    Msg(6, "kernel: machine started\n");
    return 0;
  }
  return status;
}

int ShutdownMachine(int reasonIndex) {
  Msg(6, "kernel: machine shutdown (reason %d)\n", (int)MasterExit);

  StopIOP();
  ShutdownSound();
  CloseListener();

  ShutdownGoalProto();
  return 0;
}

u32 KeybdGetData(u32 /*_mouse*/) {
  return 0;
  // ASSERT_NOT_REACHED();
}

u32 MouseGetData(u32 /*_mouse*/) {
  // ASSERT_NOT_REACHED();
  return 0;
}

/*!
 * Open a file-stream.  Name is a GOAL string. Mode is a GOAL symbol.  Use 'read for readonly
 * and anything else for write only.
 */
u64 kopen(u64 fs, u64 name, u64 mode) {
  auto file_stream = Ptr<FileStream>(fs).c();
  file_stream->mode = mode;
  file_stream->name = name;
  file_stream->flags = 0;
  lg::print("****** CALL TO kopen() ******\n");
  // sprintf(buffer, "host:%s", Ptr<String>(name)->data());
  if (!strcmp(sym_to_cstring(Ptr<Symbol4<u8>>(mode)), "read")) {
    // 0x1
    file_stream->file = ee::sceOpen(Ptr<String>(name)->data(), SCE_RDONLY);
  } else if (!strcmp(sym_to_cstring(Ptr<Symbol4<u8>>(mode)), "append")) {
    // new in jak 2!
    // 0x202
    file_stream->file = ee::sceOpen(Ptr<String>(name)->data(), SCE_CREAT | SCE_WRONLY);
  } else {
    // 0x602
    file_stream->file = ee::sceOpen(Ptr<String>(name)->data(), SCE_TRUNC | SCE_CREAT | SCE_WRONLY);
  }

  return fs;
}

void PutDisplayEnv(u32 alp) {
  // we can mostly ignore this, except for one value that sets the 'blackout' amount.
  auto* renderer = Gfx::GetCurrentRenderer();
  if (renderer) {
    renderer->set_pmode_alp(alp / 255.f);
  }
}

void aybabtu() {}

//// PC Stuff
void InitMachine_PCPort() {
  // PC Port added functions
  init_common_pc_port_functions(
      make_function_symbol_from_c,
      [](const char* name) {
        const auto result = intern_from_c(-1, 0, name);
        InternFromCInfo info{};
        info.offset = result.offset;
        return info;
      },
      make_string_from_c);

  make_function_symbol_from_c("__pc-set-levels", (void*)kmachine_extras::pc_set_levels);
  make_function_symbol_from_c("__pc-set-active-levels",
                              (void*)kmachine_extras::pc_set_active_levels);
  make_function_symbol_from_c("__pc-get-tex-remap", (void*)lookup_jakx_texture_dest_offset);
  make_function_symbol_from_c("pc-init-autosplitter-struct",
                              (void*)kmachine_extras::init_autosplit_struct);

  // discord rich presence
  make_function_symbol_from_c("pc-discord-rpc-update", (void*)kmachine_extras::update_discord_rpc);

  // debugging tools
  make_function_symbol_from_c("alloc-vagdir-names", (void*)kmachine_extras::alloc_vagdir_names);

  // external RPCs
  make_function_symbol_from_c("pc-fetch-external-speedrun-times",
                              (void*)kmachine_extras::pc_fetch_external_speedrun_times);
  make_function_symbol_from_c("pc-fetch-external-race-times",
                              (void*)kmachine_extras::pc_fetch_external_race_times);
  make_function_symbol_from_c("pc-fetch-external-highscores",
                              (void*)kmachine_extras::pc_fetch_external_highscores);
  make_function_symbol_from_c("pc-get-external-speedrun-time",
                              (void*)kmachine_extras::pc_get_external_speedrun_time);
  make_function_symbol_from_c("pc-get-external-race-time",
                              (void*)kmachine_extras::pc_get_external_race_time);
  make_function_symbol_from_c("pc-get-external-highscore",
                              (void*)kmachine_extras::pc_get_external_highscore);
  make_function_symbol_from_c("pc-get-num-external-speedrun-times",
                              (void*)kmachine_extras::pc_get_num_external_speedrun_times);
  make_function_symbol_from_c("pc-get-num-external-race-times",
                              (void*)kmachine_extras::pc_get_num_external_race_times);
  make_function_symbol_from_c("pc-get-num-external-highscores",
                              (void*)kmachine_extras::pc_get_num_external_highscores);

  // speedrunning stuff
  make_function_symbol_from_c("pc-sr-mode-get-practice-entries-amount",
                              (void*)kmachine_extras::pc_sr_mode_get_practice_entries_amount);
  make_function_symbol_from_c("pc-sr-mode-get-practice-entry-name",
                              (void*)kmachine_extras::pc_sr_mode_get_practice_entry_name);
  make_function_symbol_from_c("pc-sr-mode-get-practice-entry-continue-point",
                              (void*)kmachine_extras::pc_sr_mode_get_practice_entry_continue_point);
  make_function_symbol_from_c(
      "pc-sr-mode-get-practice-entry-history-success",
      (void*)kmachine_extras::pc_sr_mode_get_practice_entry_history_success);
  make_function_symbol_from_c(
      "pc-sr-mode-get-practice-entry-history-attempts",
      (void*)kmachine_extras::pc_sr_mode_get_practice_entry_history_attempts);
  make_function_symbol_from_c(
      "pc-sr-mode-get-practice-entry-session-success",
      (void*)kmachine_extras::pc_sr_mode_get_practice_entry_session_success);
  make_function_symbol_from_c(
      "pc-sr-mode-get-practice-entry-session-attempts",
      (void*)kmachine_extras::pc_sr_mode_get_practice_entry_session_attempts);
  make_function_symbol_from_c("pc-sr-mode-get-practice-entry-avg-time",
                              (void*)kmachine_extras::pc_sr_mode_get_practice_entry_avg_time);
  make_function_symbol_from_c("pc-sr-mode-get-practice-entry-fastest-time",
                              (void*)kmachine_extras::pc_sr_mode_get_practice_entry_fastest_time);
  make_function_symbol_from_c("pc-sr-mode-record-practice-entry-attempt!",
                              (void*)kmachine_extras::pc_sr_mode_record_practice_entry_attempt);
  make_function_symbol_from_c("pc-sr-mode-init-practice-info!",
                              (void*)kmachine_extras::pc_sr_mode_init_practice_info);
  make_function_symbol_from_c("pc-sr-mode-get-custom-category-amount",
                              (void*)kmachine_extras::pc_sr_mode_get_custom_category_amount);
  make_function_symbol_from_c("pc-sr-mode-get-custom-category-name",
                              (void*)kmachine_extras::pc_sr_mode_get_custom_category_name);
  make_function_symbol_from_c(
      "pc-sr-mode-get-custom-category-continue-point",
      (void*)kmachine_extras::pc_sr_mode_get_custom_category_continue_point);
  make_function_symbol_from_c("pc-sr-mode-init-custom-category-info!",
                              (void*)kmachine_extras::pc_sr_mode_init_custom_category_info);
  make_function_symbol_from_c("pc-sr-mode-dump-new-custom-category",
                              (void*)kmachine_extras::pc_sr_mode_dump_new_custom_category);

  // setup string constants
  auto user_dir_path = file_util::get_user_config_dir();
  intern_from_c(-1, 0, "*pc-user-dir-base-path*")->value() =
      make_string_from_c(user_dir_path.string().c_str());
  auto settings_path = file_util::get_user_settings_dir(g_game_version);
  intern_from_c(-1, 0, "*pc-settings-folder*")->value() =
      make_string_from_c(settings_path.string().c_str());
  intern_from_c(-1, 0, "*pc-settings-built-sha*")->value() =
      make_string_from_c(build_revision().c_str());
}
// End PC Stuff

void InitMachineScheme() {
  make_function_symbol_from_c("put-display-env", (void*)PutDisplayEnv);
  make_function_symbol_from_c("syncv", (void*)sceGsSyncV);
  make_function_symbol_from_c("sync-path", (void*)sceGsSyncPath);
  make_function_symbol_from_c("reset-path", (void*)sceGsResetPath);
  make_function_symbol_from_c("reset-graph", (void*)sceGsResetGraph);
  make_function_symbol_from_c("dma-sync", (void*)sceDmaSync);
  make_function_symbol_from_c("gs-put-imr", (void*)sceGsPutIMR);
  make_function_symbol_from_c("gs-get-imr", (void*)sceGsGetIMR);
  make_function_symbol_from_c("gs-store-image", (void*)sceGsExecStoreImage);
  make_function_symbol_from_c("flush-cache", (void*)FlushCache);
  make_function_symbol_from_c("cpad-open", (void*)CPadOpen);
  make_function_symbol_from_c("cpad-get-data", (void*)CPadGetData);
  make_function_symbol_from_c("mouse-get-data", (void*)MouseGetData);
  make_function_symbol_from_c("keybd-get-data", (void*)KeybdGetData);
  make_function_symbol_from_c("install-handler", (void*)InstallHandler);
  make_function_symbol_from_c("install-debug-handler", (void*)InstallDebugHandler);
  make_function_symbol_from_c("file-stream-open", (void*)kopen);
  make_function_symbol_from_c("file-stream-close", (void*)kclose);
  make_function_symbol_from_c("file-stream-length", (void*)klength);
  make_function_symbol_from_c("file-stream-seek", (void*)kseek);
  make_function_symbol_from_c("file-stream-read", (void*)kread);
  make_function_symbol_from_c("file-stream-write", (void*)kwrite);
  make_function_symbol_from_c("file-stream-mkdir", (void*)kmkdir);
  make_function_symbol_from_c("scf-get-language", (void*)DecodeLanguage);
  make_function_symbol_from_c("scf-get-time", (void*)DecodeTime);
  make_function_symbol_from_c("scf-get-aspect", (void*)DecodeAspect);
  make_function_symbol_from_c("scf-get-volume", (void*)DecodeVolume);
  make_function_symbol_from_c("scf-get-territory", (void*)DecodeTerritory);
  make_function_symbol_from_c("scf-get-timeout", (void*)DecodeTimeout);
  make_function_symbol_from_c("scf-get-inactive-timeout", (void*)DecodeInactiveTimeout);
  make_function_symbol_from_c("dma-to-iop", (void*)dma_to_iop);
  make_function_symbol_from_c("kernel-shutdown", (void*)KernelShutdown);
  // make_function_symbol_from_c("rpc-call", (void*)RpcCall);
  make_function_symbol_from_c("rpc-busy?", (void*)RpcBusy);
  make_function_symbol_from_c("test-load-dgo-c", (void*)LoadDGOTest);

  InitMachine_PCPort();

  InitSoundScheme();
  intern_from_c(-1, 0, "*stack-top*")->value() = 0x7f00000;
  intern_from_c(-1, 0, "*stack-base*")->value() = 0x7ffffff;
  intern_from_c(-1, 0, "*stack-size*")->value() = 0x100000;
  intern_from_c(-1, 0, "*kernel-boot-message*")->value() =
      intern_from_c(-1, 0, DebugBootMessage).offset;
  intern_from_c(-1, 0, "*user*")->value() = make_string_from_c(DebugBootUser);
  if (DiskBoot) {
    intern_from_c(-1, 0, "*kernel-boot-mode*")->value() = intern_from_c(-1, 0, "boot").offset;
  }
  if (strcmp(DebugBootLevel, "#f") == 0) {
    intern_from_c(-1, 0, "*kernel-boot-level*")->value() = s7.offset;
  } else {
    ASSERT_NOT_REACHED();
  }
  intern_from_c(-1, 0, "*kernel-boot-art-group*")->value() = make_string_from_c(DebugBootArtGroup);

  if (DiskBoot != 0) {
    *EnableMethodSet = *EnableMethodSet + 1;
    load_and_link_dgo_from_c("game", kglobalheap,
                             LINK_FLAG_OUTPUT_LOAD | LINK_FLAG_EXECUTE | LINK_FLAG_PRINT_LOGIN,
                             0x400000, true);
    *EnableMethodSet = *EnableMethodSet + -1;
    using namespace jakx_symbols;

    kernel_packages->value() =
        new_pair(s7.offset + FIX_SYM_GLOBAL_HEAP, *((s7 + FIX_SYM_PAIR_TYPE - 1).cast<u32>()),
                 make_string_from_c("engine"), kernel_packages->value());
    kernel_packages->value() =
        new_pair(s7.offset + FIX_SYM_GLOBAL_HEAP, *((s7 + FIX_SYM_PAIR_TYPE - 1).cast<u32>()),
                 make_string_from_c("game"), kernel_packages->value());
    kernel_packages->value() =
        new_pair(s7.offset + FIX_SYM_GLOBAL_HEAP, *((s7 + FIX_SYM_PAIR_TYPE - 1).cast<u32>()),
                 make_string_from_c("common"), kernel_packages->value());
    printf("calling play-boot!\n");
    call_goal_function_by_name("play-boot");  // new function for jak2!
  }
}

}  // namespace jakx
