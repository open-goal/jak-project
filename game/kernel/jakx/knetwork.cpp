#include "knetwork.h"

#include <array>
#include <utility>

#include "common/log/log.h"

#include "game/kernel/jakx/kfmv.h"
#include "game/kernel/jakx/kmemcard.h"
#include "game/kernel/jakx/kscheme.h"

namespace jakx {

namespace {

constexpr const char* KNET_SCERT_NAMES[] = {
    "knet-scert-function-0-args", "knet-scert-function-1-args",  "knet-scert-function-2-args",
    "knet-scert-function-3-args", "knet-scert-function-4-args",  "knet-scert-function-5-args",
    "knet-scert-function-6-args", "knet-scert-function-7-args",  "knet-scert-function-8-args",
    "knet-scert-function-9-args", "knet-scert-function-10-args",
};

constexpr const char* NETWORK_FUNCTION_NAMES[] = {
    "knet-get-local-rtc",
    "knet-test",
    "knet-file-erase",
    "knet-scert-get-extra-params",
    "knet-scert-net-get-nat-service",
    "knet-lg-init",
    "knet-lg-read",
    "knet-lg-write",
    "knet-lg-tick",
    "knet-lg-got-headset",
    "knet-lg-set-recording",
    "knet-lg-set-playback",
    "knet-lg-bytes-avail",
    "knet-lg-bytes-in-playback-queue",
    "knet-lg-aread",
    "knet-lg-awrite",
    "knet-lg-async",
    "knet-nm-init",
    "knet-nm-encode",
    "knet-nm-decode",
    "knet-nm-decode3",
    "knet-nm-decode4",
    "knet-nm-decoder-needs-input",
    "knet-nm-reset-encoder",
    "knet-nm-reset-decoder",
    "knet-eenet-get-config-list",
    "knet-eenet-start-hw",
    "knet-eenet-poll-is-started",
    "knet-eenet-shutdown",
    "knet-eenet-poll-is-shutdown",
    "knet-eenet-get-mac",
    "knet-eenet-set-filter",
    "knet-eenet-get-configname",
    "knet-eenet-dns-start",
    "knet-eenet-dns-poll",
    "knet-eenet-get-dns-addr",
    "knet-patch",
    "knet-patch-hash",
    "knet-get-static-patches",
    "knet-get-dynamic-patches",
    "knet-get-kernel-version-string",
    "knet-dopen",
    "knet-dread",
    "knet-dclose",
    "knet-mkdir",
    "knet-yield",
    "knet-eenet-bytes-used",
    "knet-udp-socket-open",
    "knet-udp-socket-close",
    "knet-udp-socket-sendto",
    "knet-udp-socket-recvfrom",
    "knet-udp-errno",
    "knet-tcp-socket-connect",
    "knet-tcp-socket-poll",
    "knet-tcp-set-sockopt",
    "knet-tcp-socket-open",
    "knet-tcp-socket-close",
    "knet-tcp-socket-send",
    "knet-tcp-socket-recv",
    "knet-tcp-errno",
    "knet-get-scus",
    "knet-dev9-present",
    "kget-audio-language-mask",
    "dnas-load",
    "dnas-unload",
    "dnas-init",
    "dnas-shutdown",
    "dnas-abort",
    "dnas-auth-net-start",
    "dnas-auth-get-unique-id",
    "dnas-auth-install",
    "dnas-get-status",
    "dnas-inst-init-mc",
    "dnas-inst-personalize-data-length-mc",
    "dnas-inst-personalize-data-mc",
    "dnas-inst-shutdown-mc",
    "knet-get-disc-flags",
    "knet-crc",
};

constexpr size_t NUM_KNET_SCERT_FUNCTIONS = std::size(KNET_SCERT_NAMES);
constexpr size_t NUM_NETWORK_FUNCTIONS = std::size(NETWORK_FUNCTION_NAMES);

u32 get_scert_function_id() {
  return intern_from_c(-1, 0, "*scert-function-id*")->value();
}

template <size_t IDX>
u64 unimplemented_network_function() {
  static bool warned = false;
  if (!warned) {
    warned = true;
    lg::warn("[knetwork] {} is not implemented", NETWORK_FUNCTION_NAMES[IDX]);
  }
  return 0;
}

template <size_t IDX>
u64 unimplemented_knet_scert_function() {
  static bool warned = false;
  if (!warned) {
    warned = true;
    lg::warn("[knetwork] {} is not implemented, *scert-function-id* is {}", KNET_SCERT_NAMES[IDX],
             get_scert_function_id());
  }
  return 0;
}

template <size_t... IDX>
constexpr std::array<u64 (*)(), sizeof...(IDX)> make_stubs(std::index_sequence<IDX...>) {
  return {&unimplemented_network_function<IDX>...};
}

template <size_t... IDX>
constexpr std::array<u64 (*)(), sizeof...(IDX)> make_knet_scert_stubs(std::index_sequence<IDX...>) {
  return {&unimplemented_knet_scert_function<IDX>...};
}

constexpr auto NETWORK_FUNCTION_STUBS =
    make_stubs(std::make_index_sequence<NUM_NETWORK_FUNCTIONS>());

constexpr auto KNET_SCERT_STUBS =
    make_knet_scert_stubs(std::make_index_sequence<NUM_KNET_SCERT_FUNCTIONS>());

constexpr u64 PSPLINK_CONNECTED = 0;
constexpr u64 PSPLINK_WAITING = -1;
constexpr u64 PSPLINK_STOPPED = -2;
bool psplink_active = false;

bool psplink_connected() {
  return psplink_active && (MC_get_secrets() & MC_SECRETS_ALL_JAK) == MC_SECRETS_ALL_JAK;
}

u64 psplink_start() {
  if (psplink_active) {
    return -1;
  }
  psplink_active = true;
  return 0;
}

u64 psplink_stop() {
  if (!psplink_active) {
    return -1;
  }
  psplink_active = false;
  return 0;
}

u64 psplink_poll() {
  if (!psplink_active) {
    return PSPLINK_STOPPED;
  }
  return psplink_connected() ? PSPLINK_CONNECTED : PSPLINK_WAITING;
}

u64 psplink_swap_data(s32 port, Ptr<s32> received, s32 /*game_complete*/) {
  if (port != 0 || !psplink_connected()) {
    return -1;
  }
  *received = 1;
  return 0;
}

u64 psplink_check_swap_data(s32 port) {
  return port == 0 && psplink_active ? 0 : -1;
}

}  // namespace

void network_bootstrap() {
  for (size_t i = 0; i < NUM_KNET_SCERT_FUNCTIONS; i++) {
    make_function_symbol_from_c(KNET_SCERT_NAMES[i], (void*)KNET_SCERT_STUBS[i]);
  }
  for (size_t i = 0; i < NUM_NETWORK_FUNCTIONS; i++) {
    make_function_symbol_from_c(NETWORK_FUNCTION_NAMES[i], (void*)NETWORK_FUNCTION_STUBS[i]);
  }
  fmv_player_bootstrap();
  make_function_symbol_from_c("mc-save-common", (void*)MC_save_common);
  make_function_symbol_from_c("mc-save-patch", (void*)MC_save_patch);
  make_function_symbol_from_c("mc-save-ghost", (void*)MC_save_ghost);
  make_function_symbol_from_c("mc-load-common", (void*)MC_load_common);
  make_function_symbol_from_c("mc-load-patch", (void*)MC_load_patch);
  make_function_symbol_from_c("mc-load-ghost", (void*)MC_load_ghost);
  make_function_symbol_from_c("mc-get-secrets", (void*)MC_get_secrets);
  make_function_symbol_from_c("psplink-start", (void*)psplink_start);
  make_function_symbol_from_c("psplink-stop", (void*)psplink_stop);
  make_function_symbol_from_c("psplink-poll", (void*)psplink_poll);
  make_function_symbol_from_c("psplink-swap-data", (void*)psplink_swap_data);
  make_function_symbol_from_c("psplink-check-swap-data", (void*)psplink_check_swap_data);
}

}  // namespace jakx
