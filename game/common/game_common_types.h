#pragma once

#include "common/listener_common.h"
#include "common/versions/versions.h"

//! Supported languages.
enum class Language {
  English = 0,
  French = 1,
  German = 2,
  Spanish = 3,
  Italian = 4,
  Japanese = 5,
  UK_English = 6,
  Portuguese = 9
};

struct GameLaunchOptions {
  GameVersion game_version;
  bool disable_display;
  int server_port;

  GameLaunchOptions() {
    game_version = GameVersion::Jak1;
    disable_display = false;
    server_port = DECI2_PORT;
  }

  GameLaunchOptions(GameVersion v, bool d) {
    game_version = v;
    disable_display = d;
    server_port = DECI2_PORT - 1 + (int)game_version;
  }
};
