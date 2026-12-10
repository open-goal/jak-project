#include "CarTextureRenderer.h"

#include <array>
#include <optional>

#include "common/log/log.h"

namespace {
constexpr u32 TARGET_SETUP_BYTES = 128;
constexpr u32 LAYER_PACKET_BYTES = 96;
constexpr u64 AD_REGS = 0xeeeeeeeeeeeeeeee;
constexpr u64 SPRITE_REGS = 0x52521;
constexpr u32 TBP_PER_FBP = 32;

u64 gif_nloop(u64 tag) {
  return tag & 0x7fff;
}

u64 gif_nreg(u64 tag) {
  return (tag >> 60) & 0xf;
}
}  // namespace

CarTextureRenderer::CarTextureRenderer() {
  glGenFramebuffers(1, &m_framebuffer);
  glGenVertexArrays(1, &m_vao);
  glGenBuffers(1, &m_vertex_buffer);
  glBindVertexArray(m_vao);

  struct Vertex {
    float x, y;
  };
  std::array<Vertex, 4> vertices = {
      Vertex{-1, -1},
      Vertex{-1, 1},
      Vertex{1, -1},
      Vertex{1, 1},
  };
  glBindBuffer(GL_ARRAY_BUFFER, m_vertex_buffer);
  glBufferData(GL_ARRAY_BUFFER, sizeof(Vertex) * 4, vertices.data(), GL_STATIC_DRAW);
  glEnableVertexAttribArray(0);
  glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, sizeof(Vertex), nullptr);
  glBindBuffer(GL_ARRAY_BUFFER, 0);
  glBindVertexArray(0);
}

CarTextureRenderer::~CarTextureRenderer() {
  glDeleteFramebuffers(1, &m_framebuffer);
  glDeleteBuffers(1, &m_vertex_buffer);
  glDeleteVertexArrays(1, &m_vao);
}

void CarTextureRenderer::handle_direct(const DmaTransfer& data, SharedRenderState* render_state) {
  if (data.size_bytes < 16) {
    return;
  }
  u64 tag = data.read_val<u64>(0);
  u64 regs = data.read_val<u64>(8);

  if (data.size_bytes == TARGET_SETUP_BYTES && regs == AD_REGS) {
    std::optional<GsFrame> frame;
    int w = 0;
    int h = 0;
    for (u32 i = 0; i < gif_nreg(tag); i++) {
      u64 value = data.read_val<u64>(16 + 16 * i);
      u8 addr = data.read_val<u8>(24 + 16 * i);
      if (addr == (u8)GsRegisterAddress::FRAME_1) {
        frame = GsFrame(value);
      } else if (addr == (u8)GsRegisterAddress::SCISSOR_1) {
        w = ((value >> 16) & 0x7ff) + 1;
        h = ((value >> 48) & 0x7ff) + 1;
      }
    }
    if (frame) {
      set_target(*frame, w, h, render_state);
    }
  } else if (data.size_bytes == LAYER_PACKET_BYTES && regs == SPRITE_REGS) {
    draw_layer(data, render_state);
  } else if (data.size_bytes == LAYER_PACKET_BYTES && (regs & 0xf) == 0xe && gif_nreg(tag) == 1) {
    for (u32 i = 0; i < gif_nloop(tag); i++) {
      u64 value = data.read_val<u64>(16 + 16 * i);
      switch ((GsRegisterAddress)data.read_val<u8>(24 + 16 * i)) {
        case GsRegisterAddress::TEX0_1:
          m_tex0 = GsTex0(value);
          break;
        case GsRegisterAddress::TEST_1:
          m_test = GsTest(value);
          break;
        case GsRegisterAddress::ALPHA_1:
          m_alpha = GsAlpha(value);
          break;
        default:
          break;
      }
    }
  } else {
    end_target();
  }
}

void CarTextureRenderer::set_target(const GsFrame& frame,
                                    int game_w,
                                    int game_h,
                                    SharedRenderState* render_state) {
  end_target();
  auto& pool = *render_state->texture_pool;
  auto tex = pool.lookup(frame.fbp() * TBP_PER_FBP);
  if (!tex || *tex == pool.get_placeholder_texture()) {
    return;
  }
  m_target = *tex;
  const auto* level = m_level.empty() ? nullptr : render_state->loader->get_tfrag3_level(m_level);
  const auto* pool_tex = pool.lookup_gpu_texture(frame.fbp() * TBP_PER_FBP);
  if (level && pool_tex) {
    for (size_t i = 0; i < level->level->textures.size(); i++) {
      const auto& level_tex = level->level->textures[i];
      auto id = PcTextureId::from_combo_id(level_tex.combo_id);
      if (level_tex.load_to_pool && id.page == pool_tex->tex_id.page &&
          id.tex == pool_tex->tex_id.tex) {
        m_target = level->textures.at(i);
        break;
      }
    }
  }

  if (!m_saved_state) {
    glGetIntegerv(GL_VIEWPORT, m_old_viewport);
    glGetIntegerv(GL_FRAMEBUFFER_BINDING, &m_old_framebuffer);
    m_saved_state = true;
  }

  GLint w, h;
  glBindTexture(GL_TEXTURE_2D, m_target);
  glGetTexLevelParameteriv(GL_TEXTURE_2D, 0, GL_TEXTURE_WIDTH, &w);
  glGetTexLevelParameteriv(GL_TEXTURE_2D, 0, GL_TEXTURE_HEIGHT, &h);
  if (w < game_w || h < game_h) {
    w = game_w;
    h = game_h;
    glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, w, h, 0, GL_RGBA, GL_UNSIGNED_INT_8_8_8_8_REV, nullptr);
  }
  glBindFramebuffer(GL_FRAMEBUFFER, m_framebuffer);
  glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, m_target, 0);
  glViewport(0, 0, w, h);
}

void CarTextureRenderer::draw_layer(const DmaTransfer& data, SharedRenderState* render_state) {
  if (!m_target) {
    return;
  }
  auto& pool = *render_state->texture_pool;
  auto tex = pool.lookup(m_tex0.tbp0());
  if (!tex || *tex == pool.get_placeholder_texture() || *tex == m_target) {
    return;
  }

  bool rgb_only = m_test.alpha_test_enable() && m_test.alpha_test() == GsTest::AlphaTest::NEVER &&
                  m_test.afail() == GsTest::AlphaFail::RGB_ONLY;
  bool blend = m_alpha.a_mode() != m_alpha.b_mode();

  auto& shader = render_state->shaders[ShaderId::CAR_TEXTURE_LAYER];
  shader.activate();
  auto rgba = data.read_val<math::Vector<u32, 4>>(16).cast<float>() / 128.f;
  glUniform1i(glGetUniformLocation(shader.id(), "tex_T0"), 0);
  glUniform4f(glGetUniformLocation(shader.id(), "rgba"), rgba.x(), rgba.y(), rgba.z(), rgba.w());
  glUniform1f(glGetUniformLocation(shader.id(), "alpha_scale"), blend ? 255.f / 128.f : 1.f);

  glDisable(GL_DEPTH_TEST);
  glColorMask(GL_TRUE, GL_TRUE, GL_TRUE, rgb_only ? GL_FALSE : GL_TRUE);
  if (blend) {
    glEnable(GL_BLEND);
    glBlendEquation(GL_FUNC_ADD);
    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
  } else {
    glDisable(GL_BLEND);
  }

  glActiveTexture(GL_TEXTURE0);
  glBindTexture(GL_TEXTURE_2D, *tex);
  glBindVertexArray(m_vao);
  glDrawArrays(GL_TRIANGLE_STRIP, 0, 4);
  glBindVertexArray(0);
  m_layer_count++;
}

void CarTextureRenderer::end_target() {
  if (m_target) {
    glBindTexture(GL_TEXTURE_2D, m_target);
    glGenerateMipmap(GL_TEXTURE_2D);
    m_target = 0;
  }
}

void CarTextureRenderer::set_level(const char* name) {
  end_target();
  m_level.assign(name, strnlen(name, 32));
}

void CarTextureRenderer::finish() {
  m_level.clear();
  end_target();
  if (m_saved_state) {
    glColorMask(GL_TRUE, GL_TRUE, GL_TRUE, GL_TRUE);
    glBindFramebuffer(GL_FRAMEBUFFER, m_old_framebuffer);
    glViewport(m_old_viewport[0], m_old_viewport[1], m_old_viewport[2], m_old_viewport[3]);
    m_saved_state = false;
  }
}
