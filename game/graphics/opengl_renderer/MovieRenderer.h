#pragma once

#include <memory>

#include "game/graphics/opengl_renderer/BucketRenderer.h"
#include "game/graphics/opengl_renderer/opengl_utils.h"
#include "game/graphics/video/VideoDecoder.h"

class MovieRenderer {
 public:
  MovieRenderer();
  ~MovieRenderer();
  MovieRenderer(const MovieRenderer&) = delete;
  MovieRenderer& operator=(const MovieRenderer&) = delete;

  void draw(const std::shared_ptr<const VideoFrame>& frame,
            bool flip_x,
            bool flip_y,
            float alpha,
            SharedRenderState* render_state,
            ScopedProfilerNode& prof);

 private:
  void upload(const std::shared_ptr<const VideoFrame>& frame);

  GLuint m_textures[3];
  int m_width = 0;
  int m_height = 0;
  std::shared_ptr<const VideoFrame> m_uploaded_frame;
  FullScreenTexDraw m_fullscreen_draw;
};
