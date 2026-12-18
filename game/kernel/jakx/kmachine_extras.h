#pragma once
#include <optional>
#include <string>

#include "common/common_types.h"
#include "common/util/json_util.h"

namespace jakx {
namespace kmachine_extras {
void update_discord_rpc(u32 discord_info);
void pc_set_levels(u32 lev_list);
void pc_set_active_levels(u32 lev_list);
u32 alloc_vagdir_names(u32 heap_sym);
inline u64 bool_to_symbol(const bool val);
void init_autosplit_struct();
void callback_fetch_external_speedrun_times(bool success,
                                            const std::string& cache_id,
                                            std::optional<std::string> result);
void callback_fetch_external_race_times(bool success,
                                        const std::string& cache_id,
                                        std::optional<std::string> result);
void callback_fetch_external_highscores(bool success,
                                        const std::string& cache_id,
                                        std::optional<std::string> result);
void pc_fetch_external_speedrun_times(u32 speedrun_id_ptr);
void pc_fetch_external_race_times(u32 race_id_ptr);
void pc_fetch_external_highscores(u32 highscore_id_ptr);
void pc_get_external_speedrun_time(u32 speedrun_id_ptr,
                                   s32 index,
                                   u32 name_dest_ptr,
                                   u32 time_dest_ptr);
void pc_get_external_race_time(u32 race_id_ptr, s32 index, u32 name_dest_ptr, u32 time_dest_ptr);
void pc_get_external_highscore(u32 highscore_id_ptr,
                               s32 index,
                               u32 name_dest_ptr,
                               u32 time_dest_ptr);
s32 pc_get_num_external_speedrun_times(u32 speedrun_id_ptr);
s32 pc_get_num_external_race_times(u32 race_id_ptr);
s32 pc_get_num_external_highscores(u32 highscore_id_ptr);
s32 pc_sr_mode_get_practice_entries_amount();
void pc_sr_mode_get_practice_entry_name(s32 entry_index, u32 name_str_ptr);
void pc_sr_mode_get_practice_entry_continue_point(s32 entry_index, u32 name_str_ptr);
s32 pc_sr_mode_get_practice_entry_history_success(s32 entry_index);
s32 pc_sr_mode_get_practice_entry_history_attempts(s32 entry_index);
s32 pc_sr_mode_get_practice_entry_session_success(s32 entry_index);
s32 pc_sr_mode_get_practice_entry_session_attempts(s32 entry_index);
void pc_sr_mode_get_practice_entry_avg_time(s32 entry_index, u32 time_str_ptr);
void pc_sr_mode_get_practice_entry_fastest_time(s32 entry_index, u32 time_str_ptr);
u64 pc_sr_mode_record_practice_entry_attempt(s32 entry_index, u32 success_bool, u32 time);
void pc_sr_mode_init_practice_info(s32 entry_index, u32 speedrun_practice_obj_ptr);
s32 pc_sr_mode_get_custom_category_amount();
void pc_sr_mode_get_custom_category_name(s32 entry_index, u32 name_str_ptr);
void pc_sr_mode_get_custom_category_continue_point(s32 entry_index, u32 name_str_ptr);
void pc_sr_mode_init_custom_category_info(s32 entry_index, u32 speedrun_custom_category_ptr);
void pc_sr_mode_dump_new_custom_category(u32 speedrun_custom_category_ptr);

enum class DiscordEventDisplay : s32 { LAPS = 0, SCORE = 1, KILLS = 2 };
enum class DiscordEventPhase : s32 { STARTING = 0, RUNNING = 1, FINISHED = 2 };

struct DiscordInfo {
  u32 status;                   // string
  u32 level;                    // string
  u32 cutscene;                 // symbol
  float percent_completed;      // float
  s32 current_vehicle;          // int32
  u32 in_event;                 // symbol
  u32 mode;                     // string
  u32 track;                    // string
  DiscordEventDisplay display;  // int32
  DiscordEventPhase phase;      // int32
  s32 lap;                      // int32
  s32 lap_count;                // int32
  s32 rank;                     // int32
  s32 player_count;             // int32
  s32 score;                    // int32
  s32 kills;                    // int32
  s32 deaths;                   // int32
  s32 local_players;            // int32
  u32 driver;                   // string
  u32 customizing;              // symbol
};

enum class VehicleType : s32 {
  mongoose = 0,
  falcon = 1,
  wombat = 2,
  possum = 3,
  bobcat = 4,
  cougar = 5,
  wolf = 6,
  bear = 7,
  leopard = 8,
  panther = 9,
  tiger = 10,
  cheetah = 11,
  gila = 12,
  snake = 13,
  daxtermobile = 14,
  drone = 15,
};

const std::map<VehicleType, std::string> vehicle_remap = {
    {VehicleType::mongoose, "Naughty Dog"},
    {VehicleType::falcon, "Road Blade"},
    {VehicleType::wombat, "Street Grinder"},
    {VehicleType::possum, "Basher"},
    {VehicleType::bobcat, "Dragonfly"},
    {VehicleType::cougar, "Howler 99"},
    {VehicleType::wolf, "Firebat"},
    {VehicleType::bear, "Anvil RTX"},
    {VehicleType::leopard, "Hammer Head"},
    {VehicleType::panther, "Roadhog"},
    {VehicleType::tiger, "Javelin X"},
    {VehicleType::cheetah, "Havoc V12"},
    {VehicleType::gila, "Boomer"},
    {VehicleType::snake, "Sand Shark"},
    {VehicleType::daxtermobile, "Daxtermobile"},
};

inline std::string VehicleTypeToString(VehicleType v) {
  return vehicle_remap.find(v) != vehicle_remap.end() ? vehicle_remap.at(v) : "Unknown";
}

const std::map<VehicleType, std::string> vehicle_image_keys = {
    {VehicleType::mongoose, "mongoose"},
    {VehicleType::falcon, "falcon"},
    {VehicleType::wombat, "wombat"},
    {VehicleType::possum, "possum"},
    {VehicleType::bobcat, "bobcat"},
    {VehicleType::cougar, "cougar"},
    {VehicleType::wolf, "wolf"},
    {VehicleType::bear, "bear"},
    {VehicleType::leopard, "leopard"},
    {VehicleType::panther, "panther"},
    {VehicleType::tiger, "tiger"},
    {VehicleType::cheetah, "cheetah"},
    {VehicleType::gila, "gila"},
    {VehicleType::snake, "snake"},
    {VehicleType::daxtermobile, "daxtermobile"},
};

inline std::string VehicleTypeToImageKey(VehicleType v) {
  return vehicle_image_keys.find(v) != vehicle_image_keys.end() ? vehicle_image_keys.at(v) : "";
}

// To speed up finding the auto-splitter block in GOAL memory
// all this has is a marker for LiveSplit to find, and then the pointer
// to the symbol
struct AutoSplitterBlock {
  const char marker[20] = "UnLiStEdStRaTs_JaKx";
  u64 pointer_to_symbol = 0;
};

extern AutoSplitterBlock g_auto_splitter_block_jakx;

struct SpeedrunPracticeEntryHistoryAttempt {
  std::optional<float> time;
};
void to_json(json& j, const SpeedrunPracticeEntryHistoryAttempt& obj);
void from_json(const json& j, SpeedrunPracticeEntryHistoryAttempt& obj);

struct SpeedrunPracticeEntry {
  std::string name;
  std::string continue_point_name;
  u64 flags;
  u64 completed_task;
  u64 features;
  u64 secrets;
  u64 vehicles;
  std::vector<float> starting_position;
  std::vector<float> starting_rotation;
  std::vector<float> starting_camera_position;
  std::vector<float> starting_camera_rotation;
  std::vector<float> start_zone_v1;
  std::vector<float> start_zone_v2;
  std::optional<std::vector<float>> end_zone_v1;
  std::optional<std::vector<float>> end_zone_v2;
  std::optional<u64> end_task;
  std::map<std::string, std::vector<SpeedrunPracticeEntryHistoryAttempt>> history;
};
void to_json(json& j, const SpeedrunPracticeEntry& obj);
void from_json(const json& j, SpeedrunPracticeEntry& obj);

struct SpeedrunPracticeState {
  s32 current_session_id;
  s32 total_attempts;
  s32 total_successes;
  s32 session_attempts;
  s32 session_successes;
  double total_time;
  float average_time;
  float fastest_time;
};

struct ObjectiveZoneInitParams {
  float v1[4];
  float v2[4];
};

struct Vector {
  float data[4];
};

struct Matrix {
  float data[16];
};

struct SpeedrunPracticeObjective {
  s32 index;
  u8 pad1[4];
  u64 flags;
  u8 completed_task;
  u8 pad2[7];
  u64 features;
  u64 secrets;
  u64 vehicles;
  u32 starting_position;         // Vector
  u32 starting_rotation;         // Vector
  u32 starting_camera_position;  // Vector
  u32 starting_camera_rotation;  // Matrix
  u8 end_task;
  u32 start_zone_init_params;  // ObjectiveZoneInitParams
  u32 start_zone;              // irrelevant for cpp
  u32 end_zone_init_params;    // ObjectiveZoneInitParams
  u32 end_zone;                // irrelevant for cpp
};

struct SpeedrunCustomCategoryEntry {
  std::string name;
  u64 secrets;
  u64 features;
  u64 vehicles;
  u64 forbidden_features;
  u64 cheats;
  std::string continue_point_name;
  u64 completed_task;
};
void to_json(json& j, const SpeedrunCustomCategoryEntry& obj);
void from_json(const json& j, SpeedrunCustomCategoryEntry& obj);

struct SpeedrunCustomCategory {
  s32 index;
  u64 secrets;
  u64 features;
  u64 vehicles;
  u64 forbidden_features;
  u64 cheats;
  u8 completed_task;
};

}  // namespace kmachine_extras
}  // namespace jakx
