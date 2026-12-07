#pragma once

#include "game/graphics/opengl_renderer/BucketRenderer.h"
#include "game/graphics/opengl_renderer/background/background_common.h"

/*!
 * The VisDataHandler copies visibility data from add-pc-port-background-data for the background
 * renderers.
 */
class VisDataHandler : public BucketRenderer {
 public:
  VisDataHandler(const std::string& name, int my_id);
  void render(DmaFollower& dma, SharedRenderState* render_state, ScopedProfilerNode& prof) override;
  void draw_debug_window() override;
  void select_viewport(SharedRenderState* render_state, int viewport);

 private:
  struct LevelStats {
    bool has_vis = false;
    int num_visible = 0;
  };
  static constexpr int kMaxLevels = 32;
  LevelStats m_stats[kMaxLevels];
  bool m_count_vis = false;
  TfragPcPortData m_pc_port_data[SharedRenderState::MAX_VIEWPORTS];
  int m_num_viewports = 0;
  // min x, min y, width, height, full screen width, full screen height
  s16 m_viewport_rect[SharedRenderState::MAX_VIEWPORTS][8];
};
