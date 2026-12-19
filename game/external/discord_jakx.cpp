#include "discord_jakx.h"

namespace jakx {
const std::map<std::string, std::string> level_names = {
    {"jungle", "Forbidden Jungle"},
    {"snow", "Frozen Speedway"},
    {"kras", "Kras City"},
    {"canyon", "Canyon Run"},
    {"canspar", "Beachfront Drive"},
    {"temple", "Precursor Temple"},
    {"spartem", "Badland Sanctuary"},
    {"haven", "Haven City"},
    {"havjung", "City Outskirts"},
    {"havsew", "Waterworks Circuit"},
    {"havtour", "Eastern Tour"},
    {"ice", "Icebound Citadel"},
    {"sewer", "Sewer Raceway"},
    {"coliseum", "Mar Coliseum"},
    {"desarena", "Desert Arena"},
    {"snobowl", "Ice Pit"},
    {"cliffs", "Clifftop Battlefield"},
    {"spargus", "Spargus City"},
    {"spatour", "Northern Tour"},
    {"docks", "Loading Docks"},
    {"dockkra", "Waterfront Loop"},
    {"dromdoc", "Seaport Strip"},
    {"kcross", "Dirt Stadium"},
    {"peak", "Mountaintop Highway"},
    {"iceberg", "Glacier Alley"},
    {"icepass", "Timberline Track"},
    {"drome", "Dethdrome"},
    {"kratour", "Western Tour"},
    {"icetour", "Southern Tour"},
    {"desisle", "Wasteland Isle"},
    {"atoll", "Atoll Arena"},
    {"garage", "The Garage"},
};

// for remapping sub-level names to the matching one in level_names
std::map<std::string, std::string> level_name_remap = {
    {"junglex", "jungle"},    {"jungley", "jungle"},    {"junglea", "jungle"},
    {"jungleb", "jungle"},    {"junglec", "jungle"},    {"jungled", "jungle"},
    {"junglee", "jungle"},    {"junglef", "jungle"},    {"jungleg", "jungle"},
    {"jungles", "jungle"},    {"jungtbox", "jungle"},   {"jungtrn", "jungle"},
    {"junglew", "jungle"},    {"jungfoot", "jungle"},   {"junglett", "jungle"},
    {"snowfoot", "snow"},     {"snowtt", "snow"},       {"snowx", "snow"},
    {"snows", "snow"},        {"snowtbox", "snow"},     {"snowtrn2", "snow"},
    {"drone", "snow"},        {"krasw", "kras"},        {"krass", "kras"},
    {"krastbox", "kras"},     {"krastrn", "kras"},      {"krasa", "kras"},
    {"krasb", "kras"},        {"krasc", "kras"},        {"krasx", "kras"},
    {"krasy", "kras"},        {"krasfoot", "kras"},     {"krastt", "kras"},
    {"kraswfma", "kras"},     {"krasastg", "kras"},     {"krasafma", "kras"},
    {"krasbfma", "kras"},     {"krascfma", "kras"},     {"introcst", "kras"},
    {"tsk2a", "kras"},        {"tsk2b", "kras"},        {"tsk2c", "kras"},
    {"tsk5b", "kras"},        {"tsk12a", "kras"},       {"tsk12b", "kras"},
    {"tsk32c", "kras"},       {"tsk80a", "kras"},       {"tsk81a", "kras"},
    {"tsk81b", "kras"},       {"tsk100a", "kras"},      {"tsk100b", "kras"},
    {"tsk100c", "kras"},      {"tsk165b", "kras"},      {"tsk165c", "kras"},
    {"tsk166e", "kras"},      {"tsk166f", "kras"},      {"introblv", "kras"},
    {"introblp", "kras"},     {"canfoot", "canyon"},    {"canyontt", "canyon"},
    {"canyons", "canyon"},    {"canyonw", "canyon"},    {"canyona", "canyon"},
    {"canyonb", "canyon"},    {"canyonc", "canyon"},    {"canyond", "canyon"},
    {"canyone", "canyon"},    {"canyonx", "canyon"},    {"canyony", "canyon"},
    {"cantbox", "canyon"},    {"cnspfoot", "canspar"},  {"cnsptt", "canspar"},
    {"cansparw", "canspar"},  {"canspars", "canspar"},  {"cansparx", "canspar"},
    {"canspary", "canspar"},  {"cnsptbox", "canspar"},  {"tsk80b", "canspar"},
    {"tempfoot", "temple"},   {"templett", "temple"},   {"templew", "temple"},
    {"temples", "temple"},    {"templea", "temple"},    {"templeb", "temple"},
    {"templec", "temple"},    {"templed", "temple"},    {"templee", "temple"},
    {"templex", "temple"},    {"templey", "temple"},    {"temptbox", "temple"},
    {"sptmfoot", "spartem"},  {"sptmtt", "spartem"},    {"spartems", "spartem"},
    {"spartemw", "spartem"},  {"spartemx", "spartem"},  {"spartemy", "spartem"},
    {"sptmtbox", "spartem"},  {"havena", "haven"},      {"havenb", "haven"},
    {"havenc", "haven"},      {"havend", "haven"},      {"havene", "haven"},
    {"havenx", "haven"},      {"haveny", "haven"},      {"havens", "haven"},
    {"havntbox", "haven"},    {"havenw", "haven"},      {"havnfoot", "haven"},
    {"havtt", "haven"},       {"tsk5a", "haven"},       {"tsk21a", "haven"},
    {"tsk32b", "haven"},      {"havjungs", "havjung"},  {"havjungw", "havjung"},
    {"havjungx", "havjung"},  {"havjungy", "havjung"},  {"hvjgtbox", "havjung"},
    {"hjngfoot", "havjung"},  {"hvjgtt", "havjung"},    {"havsews", "havsew"},
    {"havseww", "havsew"},    {"havsewx", "havsew"},    {"havsewy", "havsew"},
    {"hvswtbox", "havsew"},   {"hvswfoot", "havsew"},   {"hvswtt", "havsew"},
    {"havtours", "havtour"},  {"havtourw", "havtour"},  {"havttbox", "havtour"},
    {"havtfoot", "havtour"},  {"hvtrtt", "havtour"},    {"icefoot", "ice"},
    {"icett", "ice"},         {"icetrn", "ice"},        {"icea", "ice"},
    {"iceb", "ice"},          {"icec", "ice"},          {"iced", "ice"},
    {"icew", "ice"},          {"icex", "ice"},          {"icey", "ice"},
    {"ices", "ice"},          {"icetbox", "ice"},       {"sewera", "sewer"},
    {"sewera2", "sewer"},     {"sewera3", "sewer"},     {"sewerb", "sewer"},
    {"sewerc", "sewer"},      {"sewerd", "sewer"},      {"sewere", "sewer"},
    {"sewerf", "sewer"},      {"sewers", "sewer"},      {"sewerw", "sewer"},
    {"sewerx", "sewer"},      {"sewtbox", "sewer"},     {"sewfoot", "sewer"},
    {"sewertt", "sewer"},     {"coliseux", "coliseum"}, {"colhunt", "coliseum"},
    {"coliseus", "coliseum"}, {"colart", "coliseum"},   {"coliclct", "coliseum"},
    {"colirev", "coliseum"},  {"colictf", "coliseum"},  {"desarens", "desarena"},
    {"desart", "desarena"},   {"desactf", "desarena"},  {"deshunt", "desarena"},
    {"deshunt2", "desarena"}, {"desrev", "desarena"},   {"desarenx", "desarena"},
    {"desclct", "desarena"},  {"snobowls", "snobowl"},  {"snobowlx", "snobowl"},
    {"sbwlctf", "snobowl"},   {"snobart", "snobowl"},   {"cliffss", "cliffs"},
    {"cliffart", "cliffs"},   {"cliftrn", "cliffs"},    {"clifhunt", "cliffs"},
    {"clifctf", "cliffs"},    {"cliffsx", "cliffs"},    {"sparfoot", "spargus"},
    {"spartt", "spargus"},    {"spargusa", "spargus"},  {"spargusb", "spargus"},
    {"spargusc", "spargus"},  {"spargusd", "spargus"},  {"sparguse", "spargus"},
    {"spargusx", "spargus"},  {"spargusy", "spargus"},  {"sprgstbx", "spargus"},
    {"sparguss", "spargus"},  {"spargusw", "spargus"},  {"jakndax", "spargus"},
    {"rynash", "spargus"},    {"tsk25a", "spargus"},    {"spatfoot", "spatour"},
    {"sptrtt", "spatour"},    {"spatourw", "spatour"},  {"spatours", "spatour"},
    {"spattbox", "spatour"},  {"dockfoot", "docks"},    {"dkkrfoot", "docks"},
    {"dockstt", "docks"},     {"docksw", "docks"},      {"docksx", "docks"},
    {"dockss", "docks"},      {"docksa", "docks"},      {"docksb", "docks"},
    {"docksc", "docks"},      {"docksd", "docks"},      {"dockse", "docks"},
    {"docktbox", "docks"},    {"dkkrtbox", "docks"},    {"dkkrtt", "dockkra"},
    {"dockkras", "dockkra"},  {"dockkraw", "dockkra"},  {"dockkrax", "dockkra"},
    {"dockkray", "dockkra"},  {"drdkfoot", "dromdoc"},  {"drdktt", "dromdoc"},
    {"dromdocs", "dromdoc"},  {"dromdocw", "dromdoc"},  {"dromdocx", "dromdoc"},
    {"dromdocy", "dromdoc"},  {"drdktbox", "dromdoc"},  {"kcrosss", "kcross"},
    {"kcrosctf", "kcross"},   {"kcrsplow", "kcross"},   {"kcrosart", "kcross"},
    {"kcrsclct", "kcross"},   {"kcrossx", "kcross"},    {"peakfoot", "peak"},
    {"peaktt", "peak"},       {"peaks", "peak"},        {"peakw", "peak"},
    {"peaka", "peak"},        {"peakb", "peak"},        {"peakc", "peak"},
    {"peakd", "peak"},        {"peake", "peak"},        {"peakx", "peak"},
    {"peaktbox", "peak"},     {"icebfoot", "iceberg"},  {"icbgtt", "iceberg"},
    {"icebergs", "iceberg"},  {"icebergw", "iceberg"},  {"icebergx", "iceberg"},
    {"icebergy", "iceberg"},  {"icebtbox", "iceberg"},  {"tsk33a", "iceberg"},
    {"icepfoot", "icepass"},  {"icpstt", "icepass"},    {"icepasss", "icepass"},
    {"icepassw", "icepass"},  {"icepassx", "icepass"},  {"icepassy", "icepass"},
    {"iceptbox", "icepass"},  {"tsk130b", "icepass"},   {"dromfoot", "drome"},
    {"dromett", "drome"},     {"dromew", "drome"},      {"dromes", "drome"},
    {"dromex", "drome"},      {"dromey", "drome"},      {"dromea", "drome"},
    {"dromeb", "drome"},      {"dromec", "drome"},      {"dromed", "drome"},
    {"dromee", "drome"},      {"dromef", "drome"},      {"dromtbox", "drome"},
    {"tsk166c", "drome"},     {"tsk166c2", "drome"},    {"tsk166d", "drome"},
    {"tsk166d2", "drome"},    {"kratours", "kratour"},  {"kratourw", "kratour"},
    {"krattbox", "kratour"},  {"kratfoot", "kratour"},  {"krtrtt", "kratour"},
    {"icetfoot", "icetour"},  {"ictrtt", "icetour"},    {"icetours", "icetour"},
    {"icetourw", "icetour"},  {"icettbox", "icetour"},  {"desisles", "desisle"},
    {"desislex", "desisle"},  {"disleart", "desisle"},  {"desrapt", "desisle"},
    {"dislectf", "desisle"},  {"atollx", "atoll"},      {"atolls", "atoll"},
    {"atollart", "atoll"},    {"atoplow", "atoll"},     {"atollctf", "atoll"},
    {"garageb", "garage"},    {"tsk3a", "garage"},      {"tsk6a", "garage"},
    {"tsk21b", "garage"},     {"tsk32a", "garage"},     {"tsk38a", "garage"},
    {"tsk125a", "garage"},    {"tsk165a", "garage"},    {"tsk165ab", "garage"},
    {"menu2", "garage"},
};

const std::map<std::string, std::pair<char, char>> level_remap_hack = {};

void remap_hack() {
  for (auto& name : level_remap_hack) {
    auto base_name = name.first;
    auto suffix_start = name.second.first;
    auto suffix_end = name.second.second;
    for (int i = 0; i < suffix_end - suffix_start; i++) {
      auto suffix = static_cast<char>(suffix_start + i);
      std::string level(base_name);
      level.push_back(suffix);
      level_name_remap.insert(std::make_pair(level, base_name));
    }
  }
}

// levels that are not affected by time of day
const std::vector<std::string> indoor_levels = {};

// time of day string to append to level name for icons
const char* time_of_day_str(float time) {
  int hour = static_cast<int>(time);

  if (hour > 6 && hour < 19) {
    return "day";
  } else {
    return "night";
  }
}
}  // namespace jakx