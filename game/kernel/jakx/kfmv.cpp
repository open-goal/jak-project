#include "kfmv.h"

#include <algorithm>
#include <cstdio>
#include <cstring>
#include <memory>
#include <string>

#include "common/log/log.h"
#include "common/util/FileUtil.h"
#include "common/util/Timer.h"

#include "game/graphics/gfx.h"
#include "game/graphics/video/VideoDecoder.h"
#include "game/kernel/common/kscheme.h"
#include "game/kernel/jakx/kscheme.h"

namespace jakx {

namespace {

/*
  (deftype fmv-display-params (structure)
   ((display-mode        int32)
    (texture-base-page   uint32)
    (texture-width       uint32)
    (frame-base-pointer  uint32)
    (display-width       uint32)
    (display-height      uint32)
    (display-dx          int32)
    (display-dy          int32)
    (contrast            float)
    (brightness          float)
    (fast-z-clear        int32)
    (frame-buffer-mask   uint32)
    )
   )
 */
struct FmvDisplayParams {
  s32 display_mode;
  u32 texture_base_page;
  u32 texture_width;
  u32 frame_base_pointer;
  u32 display_width;
  u32 display_height;
  s32 display_dx;
  s32 display_dy;
  float contrast;
  float brightness;
  s32 fast_z_clear;
  u32 frame_buffer_mask;
};

/*
  (deftype fmv-player-params (structure)
    ((display-mode       fmv-display-params  :inline)
     (file-init          basic)
     (file-read          basic)
     (get-time           basic)
     (video-type         int32)
     (zoom-mode          int32)
     (upper-field-first  int32)
     (buffer-mode        int32)
     (work-mem           uint32)
     (work-mem-size      uint32)
     )
    )
 */
struct FmvPlayerParams {
  FmvDisplayParams display;
  u32 file_init;
  u32 file_read;
  u32 get_time;
  s32 video_type;
  s32 zoom_mode;
  s32 upper_field_first;
  s32 buffer_mode;
  u32 work_mem;
  u32 work_mem_size;
};
static_assert(sizeof(FmvPlayerParams) == 0x54, "FmvPlayerParams size");

// draw movie frames to a texture anim slot
constexpr s32 DISPLAY_MODE_TEXTURE = 0xff;
constexpr double TIME_UNITS_PER_SECOND = 1024.0;
constexpr s32 TIME_UNKNOWN = -2;
constexpr u32 WORK_MEM_SIZE = 0x10000;
constexpr int MAX_FRAMES_PER_WORK = 8;

struct FmvPlayer {
  bool initted = false;
  bool started = false;
  bool paused = false;
  bool at_end = false;
  FmvPlayerParams params = {};
  std::unique_ptr<VideoDecoder> decoder;
  std::shared_ptr<VideoFrame> cur_frame;
  std::shared_ptr<VideoFrame> next_frame;
  u32 frames_decoded = 0;
  u32 total_frames = 0;
  u32 pending_caption = 0;
  u32 cur_caption = 0;
  double last_time = 0;
  Timer time_since_last_time;
};

FmvPlayer player;

bool texture_mode() {
  return player.params.display.display_mode == DISPLAY_MODE_TEXTURE;
}

fs::path movie_file_path() {
  auto name_sym = intern_from_c(-1, 0, "*fmv-m2v-name*");
  std::string name = Ptr<String>(name_sym->value())->data();
  std::transform(name.begin(), name.end(), name.begin(), toupper);
  return file_util::get_jak_project_dir() / "out" / game_version_names[g_game_version] / "iso" /
         name;
}

u32 read_total_frames(const fs::path& file_path) {
  u32 header[4] = {};
  auto fp = file_util::open_file(file_path, "rb");
  if (fp) {
    if (fread(header, sizeof(header), 1, fp) != 1 || memcmp(header, "ipum", 4) != 0) {
      header[3] = 0;
    }
    fclose(fp);
  }
  return header[3] ? header[3] : UINT32_MAX;
}

bool decode_frame() {
  if (player.at_end) {
    return false;
  }
  auto frame = std::make_shared<VideoFrame>();
  if (!player.decoder->next_frame(frame.get())) {
    player.at_end = true;
    return false;
  }
  player.next_frame = std::move(frame);
  player.frames_decoded++;
  return true;
}

void update_file_progress() {
  if (player.params.file_read) {
    call_goal(Ptr<Function>(player.params.file_read), 0, 0, 0, s7.offset, g_ee_main_mem);
  }
}

double movie_time() {
  s32 time = TIME_UNKNOWN;
  if (player.params.get_time) {
    time = call_goal(Ptr<Function>(player.params.get_time), 0, 0, 0, s7.offset, g_ee_main_mem);
  }
  if (time >= 0) {
    player.last_time = std::max(player.last_time, time / TIME_UNITS_PER_SECOND);
    player.time_since_last_time.start();
    return player.last_time;
  }
  return player.last_time + player.time_since_last_time.getSeconds();
}

u64 fmv_get_mem_requirements(s32 /*width*/, s32 /*height*/, s32 /*video_type*/, s32 /*buffers*/) {
  return WORK_MEM_SIZE;
}

u64 fmv_player_init(Ptr<FmvPlayerParams> params) {
  if (!params.offset || !params->file_init || !params->file_read || !params->work_mem ||
      !params->work_mem_size || player.initted) {
    return 0;
  }
  s32 mode = params->display.display_mode;
  if (mode != DISPLAY_MODE_TEXTURE && (mode < 0 || mode > 3)) {
    return 0;
  }
  player = FmvPlayer();
  player.params = *params;
  player.initted = true;
  if (!texture_mode()) {
    Gfx::discard_next_chain();
  }
  return 1;
}

u64 fmv_player_start(u32 /*unused*/, u32 paused) {
  if (!player.initted || player.started) {
    return 0;
  }
  auto file_path = movie_file_path();
  player.decoder = open_video_decoder(file_path.string());
  if (!player.decoder) {
    lg::error("[fmv] can't play {}", file_path.string());
    return 0;
  }
  lg::info("[fmv] playing {}", file_path.string());
  player.total_frames = read_total_frames(file_path);
  player.frames_decoded = 0;
  player.at_end = false;
  player.cur_frame = nullptr;
  player.next_frame = nullptr;
  player.last_time = 0;
  player.time_since_last_time.start();
  player.paused = !texture_mode() && paused != 0;
  player.started = true;
  update_file_progress();
  return 1;
}

u64 fmv_player_stop(u32 /*now*/) {
  if (player.initted && player.started) {
    if (texture_mode()) {
      set_movie_texture_frame(nullptr);
    }
    player.decoder = nullptr;
    player.cur_frame = nullptr;
    player.next_frame = nullptr;
    player.started = false;
  }
  return 0;
}

void fmv_player_set_pause(u32 paused) {
  if (!texture_mode()) {
    if (player.paused && !paused) {
      player.time_since_last_time.start();
    }
    player.paused = paused != 0;
  }
}

void fmv_player_idle() {
  if (!player.initted || !player.started) {
    return;
  }
  if (decode_frame()) {
    player.cur_frame = std::move(player.next_frame);
    player.next_frame = nullptr;
    if (texture_mode()) {
      set_movie_texture_frame(player.cur_frame);
    }
  } else {
    player.frames_decoded = player.total_frames;
  }
  update_file_progress();
}

u64 fmv_player_work() {
  if (!player.initted || !player.started) {
    return 0;
  }
  if (texture_mode()) {
    fmv_player_idle();
    return 1;
  }

  if (!player.paused) {
    double time = movie_time();
    for (int i = 0; i < MAX_FRAMES_PER_WORK; i++) {
      if (!player.next_frame && !decode_frame()) {
        break;
      }
      if (player.cur_frame && player.next_frame->time_seconds > time) {
        break;
      }
      player.cur_frame = std::move(player.next_frame);
      player.next_frame = nullptr;
    }
    if (player.at_end && !player.next_frame) {
      return fmv_player_stop(0);
    }
  }

  player.cur_caption = player.pending_caption;
  if (player.cur_frame) {
    Gfx::send_movie_frame(player.cur_frame, player.cur_caption);
  }
  return 1;
}

void fmv_player_set_caption(u32 caption_dma) {
  player.pending_caption = caption_dma;
}

u64 fmv_player_get_caption() {
  return player.cur_caption;
}

u64 fmv_player_get_texture() {
  return texture_mode() && player.cur_frame ? 1 : 0;
}

void fmv_player_rewind() {
  if (player.initted && player.started && player.decoder->rewind()) {
    player.frames_decoded = 0;
    player.at_end = false;
    player.next_frame = nullptr;
    update_file_progress();
  }
}

void fmv_player_terminate() {
  if (player.initted) {
    fmv_player_stop(1);
    player.initted = false;
  }
}

void pc_fmv_player_progress(Ptr<u32> frames_decoded, Ptr<u32> total_frames) {
  *frames_decoded = player.frames_decoded;
  *total_frames = player.total_frames;
}

}  // namespace

void kfmv_init_globals() {
  player = FmvPlayer();
}

void fmv_player_bootstrap() {
  make_function_symbol_from_c("fmv-get-mem-requirements", (void*)fmv_get_mem_requirements);
  make_function_symbol_from_c("fmv-player-init", (void*)fmv_player_init);
  make_function_symbol_from_c("fmv-player-start", (void*)fmv_player_start);
  make_function_symbol_from_c("fmv-player-stop", (void*)fmv_player_stop);
  make_function_symbol_from_c("fmv-player-set-pause", (void*)fmv_player_set_pause);
  make_function_symbol_from_c("fmv-player-work", (void*)fmv_player_work);
  make_function_symbol_from_c("fmv-player-idle", (void*)fmv_player_idle);
  make_function_symbol_from_c("fmv-player-set-caption", (void*)fmv_player_set_caption);
  make_function_symbol_from_c("fmv-player-get-caption", (void*)fmv_player_get_caption);
  make_function_symbol_from_c("fmv-player-get-texture", (void*)fmv_player_get_texture);
  make_function_symbol_from_c("fmv-player-rewind", (void*)fmv_player_rewind);
  make_function_symbol_from_c("fmv-player-terminate", (void*)fmv_player_terminate);
  make_function_symbol_from_c("__pc-fmv-player-progress", (void*)pc_fmv_player_progress);
}

}  // namespace jakx
