#pragma once

#include "game/graphics/opengl_renderer/DirectRenderer.h"

class SkyViewportRenderer : public DirectRenderer {
 public:
  SkyViewportRenderer(const std::string& name, int my_id, int batch_size);
  void pre_render() override;
  void render(DmaFollower& dma, SharedRenderState* render_state, ScopedProfilerNode& prof) override;

 protected:
  void handle_frame(u64 val, SharedRenderState* render_state, ScopedProfilerNode& prof) override;

 private:
  int m_next_viewport = 0;
};
