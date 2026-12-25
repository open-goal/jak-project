#include "LoaderStages.h"

#include "Loader.h"

#include "common/global_profiler/GlobalProfiler.h"

constexpr float LOAD_BUDGET = 4.5f;
constexpr size_t MAX_BYTES_PER_FRAME = 8 * 1024 * 1024;

bool out_of_budget(const Timer& timer, const LoaderInput& data) {
  return timer.getMs() > LOAD_BUDGET || data.uploaded_bytes > MAX_BYTES_PER_FRAME;
}

template <typename T>
bool upload_buffer(GLuint buffer,
                   const std::vector<T>& elements,
                   size_t& next_idx,
                   const Timer& timer,
                   LoaderInput& data) {
  constexpr size_t CHUNK_SIZE = 1024 * 1024 / sizeof(T);
  glBindBuffer(GL_ARRAY_BUFFER, buffer);
  while (next_idx < elements.size()) {
    if (out_of_budget(timer, data)) {
      return false;
    }
    const size_t count = std::min(CHUNK_SIZE, elements.size() - next_idx);
    glBufferSubData(GL_ARRAY_BUFFER, next_idx * sizeof(T), count * sizeof(T),
                    elements.data() + next_idx);
    next_idx += count;
    data.uploaded_bytes += count * sizeof(T);
  }
  next_idx = 0;
  return true;
}

void gen_mipmaps(tfrag3::Texture& tex) {
  size_t src = 0;
  for (size_t w = tex.w, h = tex.h; w > 1 || h > 1;) {
    const size_t dx = w > 1 ? 1 : 0;
    const size_t dy = h > 1 ? w : 0;
    const size_t next_w = std::max<size_t>(1, w / 2);
    const size_t next_h = std::max<size_t>(1, h / 2);
    for (size_t y = 0; y < next_h; y++) {
      for (size_t x = 0; x < next_w; x++) {
        const u32* p = &tex.data[src + 2 * (y * w + x)];
        auto average = [&](int shift) {
          u32 sum = 0x00020002;
          for (u32 color : {p[0], p[dx], p[dy], p[dx + dy]}) {
            sum += (color >> shift) & 0x00ff00ff;
          }
          return (sum >> 2) & 0x00ff00ff;
        };
        tex.data.push_back(average(0) | (average(8) << 8));
      }
    }
    src += w * h;
    w = next_w;
    h = next_h;
  }
}

/*!
 * Upload a texture to the GPU, and give it to the pool.
 */
u64 add_texture(TexturePool& pool, const tfrag3::Texture& tex, bool is_common) {
  GLuint gl_tex;
  glActiveTexture(GL_TEXTURE0);
  glGenTextures(1, &gl_tex);
  glBindTexture(GL_TEXTURE_2D, gl_tex);
  size_t offset = 0;
  for (int level = 0; offset < tex.data.size(); level++) {
    const int w = std::max(1, tex.w >> level);
    const int h = std::max(1, tex.h >> level);
    glTexImage2D(GL_TEXTURE_2D, level, GL_RGBA, w, h, 0, GL_RGBA, GL_UNSIGNED_INT_8_8_8_8_REV,
                 &tex.data[offset]);
    offset += w * h;
  }
  float aniso = 0.0f;
  glGetFloatv(GL_MAX_TEXTURE_MAX_ANISOTROPY, &aniso);
  glTexParameterf(GL_TEXTURE_2D, GL_TEXTURE_MAX_ANISOTROPY, aniso);
  if (tex.load_to_pool) {
    TextureInput in;
    in.debug_page_name = tex.debug_tpage_name;
    in.debug_name = tex.debug_name;
    in.w = tex.w;
    in.h = tex.h;
    in.gpu_texture = gl_tex;
    in.common = is_common;
    in.id = PcTextureId::from_combo_id(tex.combo_id);
    in.src_data = (const u8*)tex.data.data();
    pool.give_texture(in);
  }

  return gl_tex;
}

class TextureLoaderStage : public LoaderStage {
 public:
  TextureLoaderStage() : LoaderStage("texture") {}
  bool run(Timer& timer, LoaderInput& data) override {
    const auto& textures = data.lev_data->level->textures;
    if (data.lev_data->textures.size() < textures.size()) {
      std::unique_lock<std::mutex> tpool_lock(data.tex_pool->mutex());
      while (data.lev_data->textures.size() < textures.size()) {
        if (out_of_budget(timer, data)) {
          return false;
        }
        auto& tex = textures[data.lev_data->textures.size()];
        data.lev_data->textures.push_back(add_texture(*data.tex_pool, tex, false));
        data.uploaded_bytes += tex.data.size() * sizeof(u32);
      }
    }
    return true;
  }
  void reset() override {}
};

class TfragLoadStage : public LoaderStage {
 public:
  TfragLoadStage() : LoaderStage("tfrag") {}
  bool run(Timer& timer, LoaderInput& data) override {
    if (m_done) {
      return true;
    }

    if (data.lev_data->level->tfrag_trees.front().empty()) {
      m_done = true;
      return true;
    }

    if (!m_opengl_created) {
      for (int geo = 0; geo < tfrag3::TFRAG_GEOS; geo++) {
        auto& in_trees = data.lev_data->level->tfrag_trees[geo];
        for (auto& in_tree : in_trees) {
          GLuint& tree_out = data.lev_data->tfrag_vertex_data[geo].emplace_back();
          glGenBuffers(1, &tree_out);
          glBindBuffer(GL_ARRAY_BUFFER, tree_out);
          glBufferData(GL_ARRAY_BUFFER,
                       in_tree.unpacked.vertices.size() * sizeof(tfrag3::PreloadedVertex), nullptr,
                       GL_STATIC_DRAW);
        }
      }
      m_opengl_created = true;
    }

    for (; m_next_geo < tfrag3::TFRAG_GEOS; m_next_geo++) {
      const auto& trees = data.lev_data->level->tfrag_trees[m_next_geo];
      for (; m_next_tree < trees.size(); m_next_tree++) {
        if (!upload_buffer(data.lev_data->tfrag_vertex_data[m_next_geo][m_next_tree],
                           trees[m_next_tree].unpacked.vertices, m_next_vert, timer, data)) {
          return false;
        }
      }
      m_next_tree = 0;
    }

    m_done = true;
    return true;
  }

  void reset() override {
    m_done = false;
    m_opengl_created = false;
    m_next_geo = 0;
    m_next_tree = 0;
    m_next_vert = 0;
  }

 private:
  bool m_done = false;
  bool m_opengl_created = false;
  u32 m_next_geo = 0;
  u32 m_next_tree = 0;
  size_t m_next_vert = 0;
};

class ShrubLoadStage : public LoaderStage {
 public:
  ShrubLoadStage() : LoaderStage("shrub") {}
  bool run(Timer& timer, LoaderInput& data) override {
    if (m_done) {
      return true;
    }

    if (data.lev_data->level->shrub_trees.empty()) {
      m_done = true;
      return true;
    }

    if (!m_opengl_created) {
      for (auto& in_tree : data.lev_data->level->shrub_trees) {
        GLuint& tree_out = data.lev_data->shrub_vertex_data.emplace_back();
        glGenBuffers(1, &tree_out);
        glBindBuffer(GL_ARRAY_BUFFER, tree_out);
        glBufferData(GL_ARRAY_BUFFER,
                     in_tree.unpacked.vertices.size() * sizeof(tfrag3::ShrubGpuVertex), nullptr,
                     GL_STATIC_DRAW);
      }
      m_opengl_created = true;
    }

    const auto& trees = data.lev_data->level->shrub_trees;
    for (; m_next_tree < trees.size(); m_next_tree++) {
      if (!upload_buffer(data.lev_data->shrub_vertex_data[m_next_tree],
                         trees[m_next_tree].unpacked.vertices, m_next_vert, timer, data)) {
        return false;
      }
    }

    m_done = true;
    return true;
  }

  void reset() override {
    m_done = false;
    m_opengl_created = false;
    m_next_tree = 0;
    m_next_vert = 0;
  }

 private:
  bool m_done = false;
  bool m_opengl_created = false;
  u32 m_next_tree = 0;
  size_t m_next_vert = 0;
};

class TieLoadStage : public LoaderStage {
 public:
  TieLoadStage() : LoaderStage("tie") {}
  bool run(Timer& timer, LoaderInput& data) override {
    if (m_done) {
      return true;
    }

    if (data.lev_data->level->tie_trees.front().empty()) {
      m_done = true;
      return true;
    }

    if (!m_opengl_created) {
      auto evt = scoped_prof("tie-opengl-create");
      for (int geo = 0; geo < tfrag3::TIE_GEOS; geo++) {
        auto& in_trees = data.lev_data->level->tie_trees[geo];
        for (auto& in_tree : in_trees) {
          LevelData::TieOpenGL& tree_out = data.lev_data->tie_data[geo].emplace_back();
          glGenBuffers(1, &tree_out.vertex_buffer);
          glBindBuffer(GL_ARRAY_BUFFER, tree_out.vertex_buffer);
          glBufferData(GL_ARRAY_BUFFER,
                       in_tree.unpacked.vertices.size() * sizeof(tfrag3::PreloadedVertex), nullptr,
                       GL_STATIC_DRAW);

          glGenBuffers(1, &tree_out.index_buffer);
          glBindBuffer(GL_ELEMENT_ARRAY_BUFFER, tree_out.index_buffer);
          glBufferData(GL_ELEMENT_ARRAY_BUFFER, in_tree.unpacked.indices.size() * sizeof(u32),
                       nullptr, GL_STATIC_DRAW);
        }
      }
      m_opengl_created = true;
    }

    for (; m_next_geo < tfrag3::TIE_GEOS; m_next_geo++) {
      const auto& trees = data.lev_data->level->tie_trees[m_next_geo];
      for (; m_next_tree < trees.size(); m_next_tree++) {
        const auto& in_tree = trees[m_next_tree];
        auto& out_tree = data.lev_data->tie_data[m_next_geo][m_next_tree];
        if (!m_verts_done) {
          if (!upload_buffer(out_tree.vertex_buffer, in_tree.unpacked.vertices, m_next_vert, timer,
                             data)) {
            return false;
          }
          m_verts_done = true;
        }
        if (!upload_buffer(out_tree.index_buffer, in_tree.unpacked.indices, m_next_vert, timer,
                           data)) {
          return false;
        }
        m_verts_done = false;

        std::vector<u32> wind_indices;
        for (auto& draw : in_tree.instanced_wind_draws) {
          wind_indices.insert(wind_indices.end(), draw.vertex_index_stream.begin(),
                              draw.vertex_index_stream.end());
        }
        if (!wind_indices.empty()) {
          out_tree.has_wind = true;
          glGenBuffers(1, &out_tree.wind_indices);
          glBindBuffer(GL_ELEMENT_ARRAY_BUFFER, out_tree.wind_indices);
          glBufferData(GL_ELEMENT_ARRAY_BUFFER, wind_indices.size() * sizeof(u32),
                       wind_indices.data(), GL_STATIC_DRAW);
          data.uploaded_bytes += wind_indices.size() * sizeof(u32);
        }
      }
      m_next_tree = 0;
    }

    m_done = true;
    return true;
  }

  void reset() override {
    m_done = false;
    m_opengl_created = false;
    m_next_geo = 0;
    m_next_tree = 0;
    m_next_vert = 0;
    m_verts_done = false;
  }

 private:
  bool m_done = false;
  bool m_opengl_created = false;
  bool m_verts_done = false;
  u32 m_next_geo = 0;
  u32 m_next_tree = 0;
  size_t m_next_vert = 0;
};

class StallLoaderStage : public LoaderStage {
 public:
  StallLoaderStage() : LoaderStage("stall") {}
  bool run(Timer&, LoaderInput& data) override {
    // don't stall merc only levels
    const auto& level = *data.lev_data->level;
    if (level.tfrag_trees.front().empty() && level.tie_trees.front().empty() &&
        level.shrub_trees.empty() && level.hfrag.vertices.empty()) {
      return true;
    }
    m_count++;
    if (m_count > 10) {
      return true;
    }
    return false;
  }

  void reset() override { m_count = 0; }

 private:
  int m_count = 0;
};

class HfragLoaderStage : public LoaderStage {
 public:
  HfragLoaderStage() : LoaderStage("hfrag") {}
  void reset() override {
    m_done = false;
    m_opengl = false;
    m_indices_uploaded = false;
    m_idx = 0;
  }

  bool run(Timer& timer, LoaderInput& data) override {
    if (m_done) {
      return true;
    }

    if (!m_opengl) {
      glGenBuffers(1, &data.lev_data->hfrag_indices);
      glBindBuffer(GL_ELEMENT_ARRAY_BUFFER, data.lev_data->hfrag_indices);
      glBufferData(GL_ELEMENT_ARRAY_BUFFER,
                   data.lev_data->level->hfrag.indices.size() * sizeof(u32), nullptr,
                   GL_STATIC_DRAW);

      glGenBuffers(1, &data.lev_data->hfrag_vertices);
      glBindBuffer(GL_ARRAY_BUFFER, data.lev_data->hfrag_vertices);
      glBufferData(GL_ARRAY_BUFFER,
                   data.lev_data->level->hfrag.vertices.size() * sizeof(tfrag3::HfragmentVertex),
                   nullptr, GL_STATIC_DRAW);
      m_opengl = true;
    }

    if (!m_indices_uploaded) {
      if (!upload_buffer(data.lev_data->hfrag_indices, data.lev_data->level->hfrag.indices, m_idx,
                         timer, data)) {
        return false;
      }
      m_indices_uploaded = true;
    }

    m_done = upload_buffer(data.lev_data->hfrag_vertices, data.lev_data->level->hfrag.vertices,
                           m_idx, timer, data);
    return m_done;
  }

 private:
  bool m_done = false;
  bool m_opengl = false;
  bool m_indices_uploaded = false;
  size_t m_idx = 0;
};

MercLoaderStage::MercLoaderStage() : LoaderStage("merc") {}
void MercLoaderStage::reset() {
  m_done = false;
  m_opengl = false;
  m_indices_uploaded = false;
  m_idx = 0;
}

bool MercLoaderStage::run(Timer& timer, LoaderInput& data) {
  if (m_done) {
    return true;
  }

  if (!m_opengl) {
    glGenBuffers(1, &data.lev_data->merc_indices);
    glBindBuffer(GL_ELEMENT_ARRAY_BUFFER, data.lev_data->merc_indices);
    glBufferData(GL_ELEMENT_ARRAY_BUFFER,
                 data.lev_data->level->merc_data.indices.size() * sizeof(u32), nullptr,
                 GL_STATIC_DRAW);

    glGenBuffers(1, &data.lev_data->merc_vertices);
    glBindBuffer(GL_ARRAY_BUFFER, data.lev_data->merc_vertices);
    glBufferData(GL_ARRAY_BUFFER,
                 data.lev_data->level->merc_data.vertices.size() * sizeof(tfrag3::MercVertex),
                 nullptr, GL_STATIC_DRAW);
    m_opengl = true;
  }

  const auto& merc_data = data.lev_data->level->merc_data;
  if (!m_indices_uploaded) {
    if (!upload_buffer(data.lev_data->merc_indices, merc_data.indices, m_idx, timer, data)) {
      return false;
    }
    m_indices_uploaded = true;
  }

  if (!upload_buffer(data.lev_data->merc_vertices, merc_data.vertices, m_idx, timer, data)) {
    return false;
  }

  m_done = true;
  for (auto& model : merc_data.models) {
    data.lev_data->merc_model_lookup[model.name] = &model;
    (*data.mercs)[model.name].push_back({&model, data.lev_data->load_id, data.lev_data});
  }
  return true;
}

std::vector<std::unique_ptr<LoaderStage>> make_loader_stages() {
  std::vector<std::unique_ptr<LoaderStage>> ret;
  ret.push_back(std::make_unique<TieLoadStage>());
  ret.push_back(std::make_unique<TextureLoaderStage>());
  ret.push_back(std::make_unique<TfragLoadStage>());
  ret.push_back(std::make_unique<ShrubLoadStage>());
  ret.push_back(std::make_unique<MercLoaderStage>());
  ret.push_back(std::make_unique<HfragLoaderStage>());
  ret.push_back(std::make_unique<StallLoaderStage>());
  return ret;
}
