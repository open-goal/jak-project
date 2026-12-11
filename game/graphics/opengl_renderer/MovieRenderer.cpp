#include "MovieRenderer.h"

MovieRenderer::MovieRenderer() {
  glGenTextures(3, m_textures);
  for (auto tex : m_textures) {
    glBindTexture(GL_TEXTURE_2D, tex);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
  }
  glBindTexture(GL_TEXTURE_2D, 0);
}

MovieRenderer::~MovieRenderer() {
  glDeleteTextures(3, m_textures);
}

void MovieRenderer::upload(const std::shared_ptr<const VideoFrame>& frame) {
  if (frame == m_uploaded_frame) {
    return;
  }
  bool new_size = frame->width != m_width || frame->height != m_height;
  m_width = frame->width;
  m_height = frame->height;
  const std::vector<u8>* planes[3] = {&frame->y, &frame->u, &frame->v};
  glPixelStorei(GL_UNPACK_ALIGNMENT, 1);
  for (int i = 0; i < 3; i++) {
    int w = i == 0 ? m_width : (m_width + 1) / 2;
    int h = i == 0 ? m_height : (m_height + 1) / 2;
    glBindTexture(GL_TEXTURE_2D, m_textures[i]);
    if (new_size) {
      glTexImage2D(GL_TEXTURE_2D, 0, GL_R8, w, h, 0, GL_RED, GL_UNSIGNED_BYTE, planes[i]->data());
    } else {
      glTexSubImage2D(GL_TEXTURE_2D, 0, 0, 0, w, h, GL_RED, GL_UNSIGNED_BYTE, planes[i]->data());
    }
  }
  glPixelStorei(GL_UNPACK_ALIGNMENT, 4);
  m_uploaded_frame = frame;
}

void MovieRenderer::draw(const std::shared_ptr<const VideoFrame>& frame,
                         bool flip_x,
                         bool flip_y,
                         float alpha,
                         SharedRenderState* render_state,
                         ScopedProfilerNode& prof) {
  upload(frame);

  auto& shader = render_state->shaders[ShaderId::MOVIE_YUV];
  shader.activate();
  glUniform1i(glGetUniformLocation(shader.id(), "tex_y"), 0);
  glUniform1i(glGetUniformLocation(shader.id(), "tex_u"), 1);
  glUniform1i(glGetUniformLocation(shader.id(), "tex_v"), 2);
  glUniform2f(glGetUniformLocation(shader.id(), "flip"), flip_x ? 1.f : 0.f, flip_y ? 0.f : 1.f);
  glUniform1f(glGetUniformLocation(shader.id(), "alpha"), alpha);
  for (int i = 0; i < 3; i++) {
    glActiveTexture(GL_TEXTURE0 + i);
    glBindTexture(GL_TEXTURE_2D, m_textures[i]);
  }
  glActiveTexture(GL_TEXTURE0);

  glDisable(GL_DEPTH_TEST);
  glDisable(GL_BLEND);
  glDisable(GL_STENCIL_TEST);
  glColorMask(GL_TRUE, GL_TRUE, GL_TRUE, GL_TRUE);
  m_fullscreen_draw.draw_bound_shader(prof);
}
