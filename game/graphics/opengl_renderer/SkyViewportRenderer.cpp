#include "SkyViewportRenderer.h"

SkyViewportRenderer::SkyViewportRenderer(const std::string& name, int my_id, int batch_size)
    : DirectRenderer(name, my_id, batch_size) {}

void SkyViewportRenderer::pre_render() {
  m_next_viewport = 0;
}

void SkyViewportRenderer::render(DmaFollower& dma,
                                 SharedRenderState* render_state,
                                 ScopedProfilerNode& prof) {
  DirectRenderer::render(dma, render_state, prof);
  render_state->select_viewport(-1);
}

void SkyViewportRenderer::handle_frame(u64,
                                       SharedRenderState* render_state,
                                       ScopedProfilerNode& prof) {
  flush_pending(render_state, prof);
  render_state->select_viewport(m_next_viewport++);
}
