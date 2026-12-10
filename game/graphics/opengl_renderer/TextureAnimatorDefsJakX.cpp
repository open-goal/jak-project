#include "game/graphics/opengl_renderer/TextureAnimator.h"

void TextureAnimator::setup_texture_anims_jakx() {
  // default-car
  {
    FixedAnimDef env;
    env.tex_name = "environment-cars-01-dest";
    env.array_idx = 0;
    env.color = math::Vector4<u8>{0, 0, 0, 0x80};
    // increased from 128x128
    env.override_size = math::Vector2<int>(512, 512);

    // car-texture-anim-layer-func
    auto& screen = env.layers.emplace_back();
    screen.kind = FixedLayerDef::Kind::FRAMEBUFFER;
    screen.end_time = 300.f;
    screen.blend_enable = false;
    screen.set_no_z_write_no_z_test();
    screen.set_clamp();
    screen.channel_masks[3] = false;  // no alpha writes.

    auto& vignette = env.layers.emplace_back();
    vignette.tex_name = "vehicle-glow-soft";
    vignette.end_time = 300.f;
    vignette.set_blend_a2_d1();
    vignette.set_no_z_write_no_z_test();
    vignette.channel_masks[3] = false;  // no alpha writes.

    // only used in the menu
    auto& highlight = env.layers.emplace_back();
    highlight.tex_name = "vehicle-glow-soft";
    highlight.end_time = 300.f;
    highlight.set_blend_b2_d1();
    highlight.set_no_z_write_no_z_test();
    highlight.channel_masks[3] = false;  // no alpha writes.

    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::DEFAULT_CAR] =
        create_fixed_anim_array({env});
  }

  // sky (texture-anim-tables.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "ocean-sky-dest";
    anim0.array_idx = 3;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.move_to_pool = true;
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "ocean-sky";
      anim0_layer0.end_time = 4500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "ocean-sky";
      anim0_layer1.end_time = 4500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "ocean-sky";
      anim0_layer2.end_time = 4500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::SKY] =
        create_fixed_anim_array({anim0});
  }
  // default-pris (texture-anim-tables.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "eco-blue-liquid-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(64, 64);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "eco-blue-liquid-01";
      anim0_layer0.end_time = 600.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
      anim0_layer0.channel_masks[3] = false;
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::DEFAULT_PRIS] =
        create_fixed_anim_array({anim0});
  }
  // default-water (texture-anim-tables.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "grid-tile";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "shield-surface-01";
      anim0_layer0.end_time = 1200.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
      anim0_layer0.channel_masks[3] = false;
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "shield-surface-01";
      anim0_layer1.end_time = 1200.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
      anim0_layer1.channel_masks[3] = false;
    }
    FixedAnimDef anim1;
    anim1.tex_name = "ufobeam-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(64, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "ufobeam";
      anim1_layer0.end_time = 300.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
      anim1_layer0.channel_masks[3] = false;
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::DEFAULT_WATER] =
        create_fixed_anim_array({anim0, anim1});
  }
  // default-hud (texture-anim-tables.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "hud-health-bar-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.move_to_pool = true;
    anim0.override_size = math::Vector2<int>(64, 64);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "hud-weapon-display-effect-01";
      anim0_layer0.end_time = 2400.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "hud-weapon-display-effect-02";
      anim0_layer1.end_time = 2400.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "hud-health-bar-01";
      anim0_layer2.end_time = 2400.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
      anim0_layer2.clamp_u = true;
      anim0_layer2.clamp_v = true;
    }
    FixedAnimDef anim1;
    anim1.tex_name = "hud-health-bar-small-01-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.move_to_pool = true;
    anim1.override_size = math::Vector2<int>(64, 64);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "hud-weapon-display-effect-01";
      anim1_layer0.end_time = 2400.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "hud-weapon-display-effect-02";
      anim1_layer1.end_time = 2400.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "hud-health-bar-small-01";
      anim1_layer2.end_time = 2400.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
      anim1_layer2.clamp_u = true;
      anim1_layer2.clamp_v = true;
    }
    FixedAnimDef anim2;
    anim2.tex_name = "hud-lighteco-bar-01-dest";
    anim2.array_idx = 2;
    anim2.color = math::Vector4<u8>{0, 0, 0, 128};
    anim2.move_to_pool = true;
    anim2.override_size = math::Vector2<int>(64, 32);
    {
      auto& anim2_layer0 = anim2.layers.emplace_back();
      anim2_layer0.tex_name = "hud-weapon-display-effect-01";
      anim2_layer0.end_time = 2400.0f;
      anim2_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim2_layer1 = anim2.layers.emplace_back();
      anim2_layer1.tex_name = "hud-weapon-display-effect-02";
      anim2_layer1.end_time = 2400.0f;
      anim2_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim2_layer2 = anim2.layers.emplace_back();
      anim2_layer2.tex_name = "hud-lighteco-bar-01";
      anim2_layer2.end_time = 2400.0f;
      anim2_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer2.set_no_z_write_no_z_test();
      anim2_layer2.clamp_u = true;
      anim2_layer2.clamp_v = true;
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::DEFAULT_HUD] =
        create_fixed_anim_array({anim0, anim1, anim2});
  }
  // ctf-water (texture-anim-tables.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "ctf-blue-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "ctf-blue";
      anim0_layer0.end_time = 600.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "ctf-alpha-01";
      anim0_layer1.end_time = 600.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "ctf-alpha-02";
      anim0_layer2.end_time = 600.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer3 = anim0.layers.emplace_back();
      anim0_layer3.kind = FixedLayerDef::Kind::SET_ALPHA;
      anim0_layer3.end_time = 300.0f;
      anim0_layer3.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer3.set_no_z_write_no_z_test();
      anim0_layer3.channel_masks[3] = false;
    }
    FixedAnimDef anim1;
    anim1.tex_name = "ctf-red-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "ctf-red";
      anim1_layer0.end_time = 600.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "ctf-alpha-01";
      anim1_layer1.end_time = 600.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "ctf-alpha-02";
      anim1_layer2.end_time = 600.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::CTF_WATER] =
        create_fixed_anim_array({anim0, anim1});
  }
  // fcshield-water (texture-anim-tables.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "fcshield-small-ball-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "fcshield-alpha-01";
      anim0_layer0.end_time = 600.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "fcshield-alpha-02";
      anim0_layer1.end_time = 600.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::FCSHIELD_WATER] =
        create_fixed_anim_array({anim0});
  }
  // this-way-water (texture-anim-tables.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "this-way-arrow-02-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(256, 256);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "this-way-scan";
      anim0_layer0.end_time = 210.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
      anim0_layer0.channel_masks[3] = false;
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "this-way-noise-alpha";
      anim0_layer1.end_time = 210.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "this-way-arrow-02";
      anim0_layer2.end_time = 210.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
      anim0_layer2.alpha_test_ref = 64 / 128.f;
    }
    FixedAnimDef anim1;
    anim1.tex_name = "jumppad-arrow-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(256, 256);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "jumppad-scan";
      anim1_layer0.end_time = 210.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
      anim1_layer0.channel_masks[3] = false;
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "jumppad-noise-alphs";
      anim1_layer1.end_time = 210.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "jumppad-arrow";
      anim1_layer2.end_time = 210.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
      anim1_layer2.alpha_test_ref = 64 / 128.f;
    }
    FixedAnimDef anim2;
    anim2.tex_name = "train-hanger-arrow-dest";
    anim2.array_idx = 2;
    anim2.color = math::Vector4<u8>{0, 0, 0, 128};
    anim2.override_size = math::Vector2<int>(256, 256);
    {
      auto& anim2_layer0 = anim2.layers.emplace_back();
      anim2_layer0.tex_name = "train-hanger-scan";
      anim2_layer0.end_time = 210.0f;
      anim2_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer0.set_no_z_write_no_z_test();
      anim2_layer0.channel_masks[3] = false;
    }
    {
      auto& anim2_layer1 = anim2.layers.emplace_back();
      anim2_layer1.tex_name = "train-hanger-noise-alphs";
      anim2_layer1.end_time = 210.0f;
      anim2_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim2_layer2 = anim2.layers.emplace_back();
      anim2_layer2.tex_name = "train-hanger-arrow";
      anim2_layer2.end_time = 210.0f;
      anim2_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer2.set_no_z_write_no_z_test();
      anim2_layer2.alpha_test_ref = 64 / 128.f;
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::THIS_WAY_WATER] =
        create_fixed_anim_array({anim0, anim1, anim2});
  }
  // ocean (texture-anim-tables.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "ocean-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.move_to_pool = true;
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "ocean";
      anim0_layer0.end_time = 4500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "ocean";
      anim0_layer1.end_time = 4500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "ocean";
      anim0_layer2.end_time = 4500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::OCEAN] =
        create_fixed_anim_array({anim0});
  }
  // atoll-water (atoll-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "atoll-oceanripple-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "atoll-oceanripple-01";
      anim0_layer0.end_time = 1800.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "atoll-oceanripple-01";
      anim0_layer1.end_time = 1800.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "atoll-oceanripple-01";
      anim0_layer2.end_time = 1800.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::ATOLL_WATER] =
        create_fixed_anim_array({anim0});
  }
  // cliffs-water (cliffs-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "clif-waterfall-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "clif-waterfall-01";
      anim0_layer0.end_time = 600.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "clif-waterfall-01";
      anim0_layer1.end_time = 600.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "clif-waterfall-01";
      anim0_layer2.end_time = 600.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::CLIFFS_WATER] =
        create_fixed_anim_array({anim0});
  }
  // havend-alpha (haven-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "havend-alpha-canal-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "havend-alpha-canal";
      anim0_layer0.end_time = 1500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "havend-alpha-canal";
      anim0_layer1.end_time = 1500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "havend-alpha-canal";
      anim0_layer2.end_time = 1500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer3 = anim0.layers.emplace_back();
      anim0_layer3.kind = FixedLayerDef::Kind::SET_ALPHA;
      anim0_layer3.end_time = 1500.0f;
      anim0_layer3.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer3.set_no_z_write_no_z_test();
      anim0_layer3.channel_masks[3] = false;
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::HAVEND_ALPHA] =
        create_fixed_anim_array({anim0});
  }
  // havend-water (haven-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "havend-water-canal-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "havend-water-canal";
      anim0_layer0.end_time = 1500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "havend-water-canal";
      anim0_layer1.end_time = 1500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "havend-water-canal";
      anim0_layer2.end_time = 1500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::HAVEND_WATER] =
        create_fixed_anim_array({anim0});
  }
  // junglee-water (havjung-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "jungle-water-tunnel-canal-flowing-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "jungle-water-tunnel-canal-flowing-01";
      anim0_layer0.end_time = 900.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "jungle-water-tunnel-canal-flowing-01";
      anim0_layer1.end_time = 900.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "jungle-water-tunnel-canal-flowing-01";
      anim0_layer2.end_time = 900.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::JUNGLEE_WATER] =
        create_fixed_anim_array({anim0});
  }
  // junglef-alpha (havjung-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "jungle-lava-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "jungle-lava-01";
      anim0_layer0.end_time = 3000.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "jungle-lava-01";
      anim0_layer1.end_time = 3000.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "jungle-lava-01";
      anim0_layer2.end_time = 3000.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer3 = anim0.layers.emplace_back();
      anim0_layer3.kind = FixedLayerDef::Kind::SET_ALPHA;
      anim0_layer3.end_time = 3000.0f;
      anim0_layer3.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer3.set_no_z_write_no_z_test();
      anim0_layer3.channel_masks[3] = false;
    }
    FixedAnimDef anim1;
    anim1.tex_name = "jungle-lava-spill-scroll-01-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(64, 64);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "jungle-lava-spill-scroll-01";
      anim1_layer0.end_time = 900.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::JUNGLEF_ALPHA] =
        create_fixed_anim_array({anim0, anim1});
  }
  // havjung-water (havjung-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "jungle-water-drivable-flowing-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "jungle-water-drivable-flowing-01";
      anim0_layer0.end_time = 900.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "jungle-water-drivable-flowing-01";
      anim0_layer1.end_time = 900.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "jungle-water-drivable-flowing-01";
      anim0_layer2.end_time = 900.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim1;
    anim1.tex_name = "jungle-waterfall-01-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "jungle-waterfall-01";
      anim1_layer0.end_time = 450.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "jungle-waterfall-01";
      anim1_layer1.end_time = 450.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "jungle-waterfall-01";
      anim1_layer2.end_time = 450.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim2;
    anim2.tex_name = "jungle-water-tunnel-canal-flowing-01-dest";
    anim2.array_idx = 2;
    anim2.color = math::Vector4<u8>{0, 0, 0, 128};
    anim2.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim2_layer0 = anim2.layers.emplace_back();
      anim2_layer0.tex_name = "jungle-water-tunnel-canal-flowing-01";
      anim2_layer0.end_time = 900.0f;
      anim2_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim2_layer1 = anim2.layers.emplace_back();
      anim2_layer1.tex_name = "jungle-water-tunnel-canal-flowing-01";
      anim2_layer1.end_time = 900.0f;
      anim2_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim2_layer2 = anim2.layers.emplace_back();
      anim2_layer2.tex_name = "jungle-water-tunnel-canal-flowing-01";
      anim2_layer2.end_time = 900.0f;
      anim2_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::HAVJUNG_WATER] =
        create_fixed_anim_array({anim0, anim1, anim2});
  }
  // junglea-water (jungle-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "jungle-water-drivable-flowing-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "jungle-water-drivable-flowing-01";
      anim0_layer0.end_time = 900.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "jungle-water-drivable-flowing-01";
      anim0_layer1.end_time = 900.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "jungle-water-drivable-flowing-01";
      anim0_layer2.end_time = 900.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim1;
    anim1.tex_name = "jungle-waterfall-01-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "jungle-waterfall-01";
      anim1_layer0.end_time = 450.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "jungle-waterfall-01";
      anim1_layer1.end_time = 450.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "jungle-waterfall-01";
      anim1_layer2.end_time = 450.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::JUNGLEA_WATER] =
        create_fixed_anim_array({anim0, anim1});
  }
  // jungleb-water (jungle-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "jungle-waterfall-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "jungle-waterfall-01";
      anim0_layer0.end_time = 450.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "jungle-waterfall-01";
      anim0_layer1.end_time = 450.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "jungle-waterfall-01";
      anim0_layer2.end_time = 450.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::JUNGLEB_WATER] =
        create_fixed_anim_array({anim0});
  }
  // jungley-water (jungle-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "jungle-water-tunnel-canal-flowing-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "jungle-water-tunnel-canal-flowing-01";
      anim0_layer0.end_time = 900.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "jungle-water-tunnel-canal-flowing-01";
      anim0_layer1.end_time = 900.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "jungle-water-tunnel-canal-flowing-01";
      anim0_layer2.end_time = 900.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::JUNGLEY_WATER] =
        create_fixed_anim_array({anim0});
  }
  // sewb-water (sewer-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "sewb-stillwater-dest";
    anim0.array_idx = 1;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "sewb-stillwater";
      anim0_layer0.end_time = 1500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "sewb-stillwater";
      anim0_layer1.end_time = 1500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "sewb-stillwater";
      anim0_layer2.end_time = 1500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim1;
    anim1.tex_name = "sewb-fallingwater-dest";
    anim1.array_idx = 2;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "sewb-fallingwater";
      anim1_layer0.end_time = 600.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "sewb-fallingwater";
      anim1_layer1.end_time = 600.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "sewb-fallingwater";
      anim1_layer2.end_time = 600.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim2;
    anim2.tex_name = "sewb-fallingwater-02-dest";
    anim2.array_idx = 3;
    anim2.color = math::Vector4<u8>{0, 0, 0, 128};
    anim2.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim2_layer0 = anim2.layers.emplace_back();
      anim2_layer0.tex_name = "sewb-fallingwater-02";
      anim2_layer0.end_time = 480.0f;
      anim2_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim2_layer1 = anim2.layers.emplace_back();
      anim2_layer1.tex_name = "sewb-fallingwater-02";
      anim2_layer1.end_time = 480.0f;
      anim2_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim2_layer2 = anim2.layers.emplace_back();
      anim2_layer2.tex_name = "sewb-fallingwater-02";
      anim2_layer2.end_time = 480.0f;
      anim2_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::SEWB_WATER] =
        create_fixed_anim_array({anim0, anim1, anim2});
  }
  // sewc-water (sewer-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "sewc-fallingwater-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "sewc-fallingwater";
      anim0_layer0.end_time = 600.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "sewc-fallingwater";
      anim0_layer1.end_time = 600.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "sewc-fallingwater";
      anim0_layer2.end_time = 600.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::SEWC_WATER] =
        create_fixed_anim_array({anim0});
  }
  // sewd-water (sewer-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "sewd-stillwater-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "sewd-stillwater";
      anim0_layer0.end_time = 1500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "sewd-stillwater";
      anim0_layer1.end_time = 1500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "sewd-stillwater";
      anim0_layer2.end_time = 1500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim1;
    anim1.tex_name = "sewd-fallingwater-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "sewd-fallingwater";
      anim1_layer0.end_time = 600.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "sewd-fallingwater";
      anim1_layer1.end_time = 600.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "sewd-fallingwater";
      anim1_layer2.end_time = 600.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::SEWD_WATER] =
        create_fixed_anim_array({anim0, anim1});
  }
  // sewe-water (sewer-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "sewe-fallingwater-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "sewe-fallingwater";
      anim0_layer0.end_time = 600.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "sewe-fallingwater";
      anim0_layer1.end_time = 600.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "sewe-fallingwater";
      anim0_layer2.end_time = 600.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::SEWE_WATER] =
        create_fixed_anim_array({anim0});
  }
  // sewf-water (sewer-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "sewf-froth-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "sewf-froth";
      anim0_layer0.end_time = 525.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
      anim0_layer0.clamp_u = true;
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "sewf-froth";
      anim0_layer1.end_time = 525.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
      anim0_layer1.clamp_u = true;
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "sewf-froth";
      anim0_layer2.end_time = 525.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
      anim0_layer2.clamp_u = true;
    }
    FixedAnimDef anim1;
    anim1.tex_name = "sewf-stillwater-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "sewf-stillwater";
      anim1_layer0.end_time = 1500.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "sewf-stillwater";
      anim1_layer1.end_time = 1500.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "sewf-stillwater";
      anim1_layer2.end_time = 1500.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::SEWF_WATER] =
        create_fixed_anim_array({anim0, anim1});
  }
  // sewx-water (sewer-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "sewb-stillwater-dest";
    anim0.array_idx = 1;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "sewb-stillwater";
      anim0_layer0.end_time = 1500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "sewb-stillwater";
      anim0_layer1.end_time = 1500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "sewb-stillwater";
      anim0_layer2.end_time = 1500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim1;
    anim1.tex_name = "sewb-fallingwater-dest";
    anim1.array_idx = 2;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "sewb-fallingwater";
      anim1_layer0.end_time = 600.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "sewb-fallingwater";
      anim1_layer1.end_time = 600.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "sewb-fallingwater";
      anim1_layer2.end_time = 600.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim2;
    anim2.tex_name = "sewb-fallingwater-02-dest";
    anim2.array_idx = 3;
    anim2.color = math::Vector4<u8>{0, 0, 0, 128};
    anim2.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim2_layer0 = anim2.layers.emplace_back();
      anim2_layer0.tex_name = "sewb-fallingwater-02";
      anim2_layer0.end_time = 480.0f;
      anim2_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim2_layer1 = anim2.layers.emplace_back();
      anim2_layer1.tex_name = "sewb-fallingwater-02";
      anim2_layer1.end_time = 480.0f;
      anim2_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim2_layer2 = anim2.layers.emplace_back();
      anim2_layer2.tex_name = "sewb-fallingwater-02";
      anim2_layer2.end_time = 480.0f;
      anim2_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim3;
    anim3.tex_name = "sewc-fallingwater-dest";
    anim3.array_idx = 4;
    anim3.color = math::Vector4<u8>{0, 0, 0, 128};
    anim3.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim3_layer0 = anim3.layers.emplace_back();
      anim3_layer0.tex_name = "sewc-fallingwater";
      anim3_layer0.end_time = 600.0f;
      anim3_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim3_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim3_layer1 = anim3.layers.emplace_back();
      anim3_layer1.tex_name = "sewc-fallingwater";
      anim3_layer1.end_time = 600.0f;
      anim3_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim3_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim3_layer2 = anim3.layers.emplace_back();
      anim3_layer2.tex_name = "sewc-fallingwater";
      anim3_layer2.end_time = 600.0f;
      anim3_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim3_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim4;
    anim4.tex_name = "sewd-stillwater-dest";
    anim4.array_idx = 5;
    anim4.color = math::Vector4<u8>{0, 0, 0, 128};
    anim4.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim4_layer0 = anim4.layers.emplace_back();
      anim4_layer0.tex_name = "sewd-stillwater";
      anim4_layer0.end_time = 1500.0f;
      anim4_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim4_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim4_layer1 = anim4.layers.emplace_back();
      anim4_layer1.tex_name = "sewd-stillwater";
      anim4_layer1.end_time = 1500.0f;
      anim4_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim4_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim4_layer2 = anim4.layers.emplace_back();
      anim4_layer2.tex_name = "sewd-stillwater";
      anim4_layer2.end_time = 1500.0f;
      anim4_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim4_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim5;
    anim5.tex_name = "sewd-fallingwater-dest";
    anim5.array_idx = 6;
    anim5.color = math::Vector4<u8>{0, 0, 0, 128};
    anim5.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim5_layer0 = anim5.layers.emplace_back();
      anim5_layer0.tex_name = "sewd-fallingwater";
      anim5_layer0.end_time = 600.0f;
      anim5_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim5_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim5_layer1 = anim5.layers.emplace_back();
      anim5_layer1.tex_name = "sewd-fallingwater";
      anim5_layer1.end_time = 600.0f;
      anim5_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim5_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim5_layer2 = anim5.layers.emplace_back();
      anim5_layer2.tex_name = "sewd-fallingwater";
      anim5_layer2.end_time = 600.0f;
      anim5_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim5_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim6;
    anim6.tex_name = "sewe-fallingwater-dest";
    anim6.array_idx = 7;
    anim6.color = math::Vector4<u8>{0, 0, 0, 128};
    anim6.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim6_layer0 = anim6.layers.emplace_back();
      anim6_layer0.tex_name = "sewe-fallingwater";
      anim6_layer0.end_time = 600.0f;
      anim6_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim6_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim6_layer1 = anim6.layers.emplace_back();
      anim6_layer1.tex_name = "sewe-fallingwater";
      anim6_layer1.end_time = 600.0f;
      anim6_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim6_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim6_layer2 = anim6.layers.emplace_back();
      anim6_layer2.tex_name = "sewe-fallingwater";
      anim6_layer2.end_time = 600.0f;
      anim6_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim6_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim7;
    anim7.tex_name = "sewf-froth-dest";
    anim7.array_idx = 9;
    anim7.color = math::Vector4<u8>{0, 0, 0, 128};
    anim7.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim7_layer0 = anim7.layers.emplace_back();
      anim7_layer0.tex_name = "sewf-froth";
      anim7_layer0.end_time = 525.0f;
      anim7_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim7_layer0.set_no_z_write_no_z_test();
      anim7_layer0.clamp_u = true;
    }
    {
      auto& anim7_layer1 = anim7.layers.emplace_back();
      anim7_layer1.tex_name = "sewf-froth";
      anim7_layer1.end_time = 525.0f;
      anim7_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim7_layer1.set_no_z_write_no_z_test();
      anim7_layer1.clamp_u = true;
    }
    {
      auto& anim7_layer2 = anim7.layers.emplace_back();
      anim7_layer2.tex_name = "sewf-froth";
      anim7_layer2.end_time = 525.0f;
      anim7_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim7_layer2.set_no_z_write_no_z_test();
      anim7_layer2.clamp_u = true;
    }
    FixedAnimDef anim8;
    anim8.tex_name = "sewf-stillwater-dest";
    anim8.array_idx = 10;
    anim8.color = math::Vector4<u8>{0, 0, 0, 128};
    anim8.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim8_layer0 = anim8.layers.emplace_back();
      anim8_layer0.tex_name = "sewf-stillwater";
      anim8_layer0.end_time = 1500.0f;
      anim8_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim8_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim8_layer1 = anim8.layers.emplace_back();
      anim8_layer1.tex_name = "sewf-stillwater";
      anim8_layer1.end_time = 1500.0f;
      anim8_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim8_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim8_layer2 = anim8.layers.emplace_back();
      anim8_layer2.tex_name = "sewf-stillwater";
      anim8_layer2.end_time = 1500.0f;
      anim8_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim8_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::SEWX_WATER] =
        create_fixed_anim_array({anim0, anim1, anim2, anim3, anim4, anim5, anim6, anim7, anim8});
  }
  // havsewx-water (havsew-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "havend-water-canal-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "havend-water-canal";
      anim0_layer0.end_time = 1500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "havend-water-canal";
      anim0_layer1.end_time = 1500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "havend-water-canal";
      anim0_layer2.end_time = 1500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim1;
    anim1.tex_name = "sewe-fallingwater-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "sewe-fallingwater";
      anim1_layer0.end_time = 600.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "sewe-fallingwater";
      anim1_layer1.end_time = 600.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "sewe-fallingwater";
      anim1_layer2.end_time = 600.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim2;
    anim2.tex_name = "sewf-froth-dest";
    anim2.array_idx = 2;
    anim2.color = math::Vector4<u8>{0, 0, 0, 128};
    anim2.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim2_layer0 = anim2.layers.emplace_back();
      anim2_layer0.tex_name = "sewf-froth";
      anim2_layer0.end_time = 525.0f;
      anim2_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer0.set_no_z_write_no_z_test();
      anim2_layer0.clamp_u = true;
    }
    {
      auto& anim2_layer1 = anim2.layers.emplace_back();
      anim2_layer1.tex_name = "sewf-froth";
      anim2_layer1.end_time = 525.0f;
      anim2_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer1.set_no_z_write_no_z_test();
      anim2_layer1.clamp_u = true;
    }
    {
      auto& anim2_layer2 = anim2.layers.emplace_back();
      anim2_layer2.tex_name = "sewf-froth";
      anim2_layer2.end_time = 525.0f;
      anim2_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim2_layer2.set_no_z_write_no_z_test();
      anim2_layer2.clamp_u = true;
    }
    FixedAnimDef anim3;
    anim3.tex_name = "sewf-stillwater-dest";
    anim3.array_idx = 3;
    anim3.color = math::Vector4<u8>{0, 0, 0, 128};
    anim3.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim3_layer0 = anim3.layers.emplace_back();
      anim3_layer0.tex_name = "sewf-stillwater";
      anim3_layer0.end_time = 1500.0f;
      anim3_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim3_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim3_layer1 = anim3.layers.emplace_back();
      anim3_layer1.tex_name = "sewf-stillwater";
      anim3_layer1.end_time = 1500.0f;
      anim3_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim3_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim3_layer2 = anim3.layers.emplace_back();
      anim3_layer2.tex_name = "sewf-stillwater";
      anim3_layer2.end_time = 1500.0f;
      anim3_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim3_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::HAVSEWX_WATER] =
        create_fixed_anim_array({anim0, anim1, anim2, anim3});
  }
  // havsewy-alpha (havsew-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "havend-alpha-canal-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "havend-alpha-canal";
      anim0_layer0.end_time = 1500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "havend-alpha-canal";
      anim0_layer1.end_time = 1500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "havend-alpha-canal";
      anim0_layer2.end_time = 1500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer3 = anim0.layers.emplace_back();
      anim0_layer3.kind = FixedLayerDef::Kind::SET_ALPHA;
      anim0_layer3.end_time = 1500.0f;
      anim0_layer3.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer3.set_no_z_write_no_z_test();
      anim0_layer3.channel_masks[3] = false;
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::HAVSEWY_ALPHA] =
        create_fixed_anim_array({anim0});
  }
  // havsewy-water (havsew-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "havend-water-canal-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "havend-water-canal";
      anim0_layer0.end_time = 1500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "havend-water-canal";
      anim0_layer1.end_time = 1500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "havend-water-canal";
      anim0_layer2.end_time = 1500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::HAVSEWY_WATER] =
        create_fixed_anim_array({anim0});
  }
  // desclct-pris (net-collectable-game.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "collectoid-eye-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(64, 16);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "collectoid-eye-01";
      anim0_layer0.end_time = 225.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
      anim0_layer0.channel_masks[3] = false;
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::DESCLCT_PRIS] =
        create_fixed_anim_array({anim0});
  }
  // kcross-water (kcross-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "kcro-water-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "kcro-water";
      anim0_layer0.end_time = 2100.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "kcro-water";
      anim0_layer1.end_time = 2100.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "kcro-water";
      anim0_layer2.end_time = 2100.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim1;
    anim1.tex_name = "kcro-water-wave-01-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "kcro-water-wave-01";
      anim1_layer0.end_time = 1800.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "kcro-water-wave-01";
      anim1_layer1.end_time = 1800.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "kcro-water-wave-01";
      anim1_layer2.end_time = 1800.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::KCROSS_WATER] =
        create_fixed_anim_array({anim0, anim1});
  }
  // dromec-water (drome-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "drmc-fallingwater-02-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "drmc-fallingwater-02";
      anim0_layer0.end_time = 600.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "drmc-fallingwater-02";
      anim0_layer1.end_time = 600.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "drmc-fallingwater-02";
      anim0_layer2.end_time = 600.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim1;
    anim1.tex_name = "drmc-froth-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "drmc-froth";
      anim1_layer0.end_time = 525.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
      anim1_layer0.clamp_u = true;
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "drmc-froth";
      anim1_layer1.end_time = 525.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
      anim1_layer1.clamp_u = true;
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "drmc-froth";
      anim1_layer2.end_time = 525.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
      anim1_layer2.clamp_u = true;
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::DROMEC_WATER] =
        create_fixed_anim_array({anim0, anim1});
  }
  // canyona-water (canyon-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "can-waterfall-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "can-waterfall";
      anim0_layer0.end_time = 600.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "can-waterfall";
      anim0_layer1.end_time = 600.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "can-waterfall";
      anim0_layer2.end_time = 600.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::CANYONA_WATER] =
        create_fixed_anim_array({anim0});
  }
  // canyonc-water (canyon-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "can-water-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "can-water";
      anim0_layer0.end_time = 4500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "can-water";
      anim0_layer1.end_time = 4500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "can-water";
      anim0_layer2.end_time = 4500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::CANYONC_WATER] =
        create_fixed_anim_array({anim0});
  }
  // canyone-water (canyon-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "can-water-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "can-water";
      anim0_layer0.end_time = 4500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "can-water";
      anim0_layer1.end_time = 4500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "can-water";
      anim0_layer2.end_time = 4500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim1;
    anim1.tex_name = "can-waterfall-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "can-waterfall";
      anim1_layer0.end_time = 600.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "can-waterfall";
      anim1_layer1.end_time = 600.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "can-waterfall";
      anim1_layer2.end_time = 600.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::CANYONE_WATER] =
        create_fixed_anim_array({anim0, anim1});
  }
  // desarena-water (desarena-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "desa-stillwater-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "desa-stillwater";
      anim0_layer0.end_time = 2100.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "desa-stillwater";
      anim0_layer1.end_time = 2100.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "desa-stillwater";
      anim0_layer2.end_time = 2100.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::DESARENA_WATER] =
        create_fixed_anim_array({anim0});
  }
  // desisle-water (desisle-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "desisle-water-wave-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "desisle-water-wave-01";
      anim0_layer0.end_time = 1800.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "desisle-water-wave-01";
      anim0_layer1.end_time = 1800.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "desisle-water-wave-01";
      anim0_layer2.end_time = 1800.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::DESISLE_WATER] =
        create_fixed_anim_array({anim0});
  }
  // templec-alpha (temple-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "temple-a-lava-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "temple-a-lava";
      anim0_layer0.end_time = 3000.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "temple-a-lava";
      anim0_layer1.end_time = 3000.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "temple-a-lava";
      anim0_layer2.end_time = 3000.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::TEMPLEC_ALPHA] =
        create_fixed_anim_array({anim0});
  }
  // templed-alpha (temple-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "temple-a-lava-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "temple-a-lava";
      anim0_layer0.end_time = 3000.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "temple-a-lava";
      anim0_layer1.end_time = 3000.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "temple-a-lava";
      anim0_layer2.end_time = 3000.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::TEMPLED_ALPHA] =
        create_fixed_anim_array({anim0});
  }
  // templed-water (temple-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "temple-a-water-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "temple-a-water";
      anim0_layer0.end_time = 4500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "temple-a-water";
      anim0_layer1.end_time = 4500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "temple-a-water";
      anim0_layer2.end_time = 4500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::TEMPLED_WATER] =
        create_fixed_anim_array({anim0});
  }
  // templee-alpha (temple-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "temple-a-lava-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "temple-a-lava";
      anim0_layer0.end_time = 3000.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "temple-a-lava";
      anim0_layer1.end_time = 3000.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "temple-a-lava";
      anim0_layer2.end_time = 3000.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::TEMPLEE_ALPHA] =
        create_fixed_anim_array({anim0});
  }
  // templex-alpha (temple-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "temple-a-lava-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "temple-a-lava";
      anim0_layer0.end_time = 3000.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "temple-a-lava";
      anim0_layer1.end_time = 3000.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "temple-a-lava";
      anim0_layer2.end_time = 3000.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim1;
    anim1.tex_name = "temple-lava-01-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "temple-lava-01";
      anim1_layer0.end_time = 900.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "temple-lava-01";
      anim1_layer1.end_time = 900.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "temple-lava-01";
      anim1_layer2.end_time = 900.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::TEMPLEX_ALPHA] =
        create_fixed_anim_array({anim0, anim1});
  }
  // templex-water (temple-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "temple-a-water-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "temple-a-water";
      anim0_layer0.end_time = 4500.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "temple-a-water";
      anim0_layer1.end_time = 4500.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "temple-a-water";
      anim0_layer2.end_time = 4500.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    FixedAnimDef anim1;
    anim1.tex_name = "temple-waterfall-01-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "temple-waterfall-01";
      anim1_layer0.end_time = 450.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer1 = anim1.layers.emplace_back();
      anim1_layer1.tex_name = "temple-waterfall-01";
      anim1_layer1.end_time = 450.0f;
      anim1_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim1_layer2 = anim1.layers.emplace_back();
      anim1_layer2.tex_name = "temple-waterfall-01";
      anim1_layer2.end_time = 450.0f;
      anim1_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::TEMPLEX_WATER] =
        create_fixed_anim_array({anim0, anim1});
  }
  // templey-water (temple-effects.gc)
  {
    FixedAnimDef anim0;
    anim0.tex_name = "temple-waterfall-01-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(128, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "temple-waterfall-01";
      anim0_layer0.end_time = 450.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "temple-waterfall-01";
      anim0_layer1.end_time = 450.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
    }
    {
      auto& anim0_layer2 = anim0.layers.emplace_back();
      anim0_layer2.tex_name = "temple-waterfall-01";
      anim0_layer2.end_time = 450.0f;
      anim0_layer2.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer2.set_no_z_write_no_z_test();
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::TEMPLEY_WATER] =
        create_fixed_anim_array({anim0});
  }

  // kras-alpha (kras-effects.gc)
  {
    struct ClutLayer {
      const char* tex_name;
      float start_time;
      float end_time;
    };
    const auto make_anim = [](const char* tex_name, int array_idx,
                              const std::vector<ClutLayer>& layers) {
      FixedAnimDef anim;
      anim.tex_name = tex_name;
      anim.array_idx = array_idx;
      anim.color = math::Vector4<u8>{0, 0, 0, 128};
      for (const auto& l : layers) {
        auto& layer = anim.layers.emplace_back();
        layer.kind = FixedLayerDef::Kind::ADD_CLUT;
        layer.tex_name = l.tex_name;
        layer.start_time = l.start_time;
        layer.end_time = l.end_time;
      }
      return anim;
    };
    auto anim0 = make_anim(
        "kras-sign-02-dest", 0,
        {
            {"kras-sign-b-neon-00", 0.0f, 1000.0f},   {"kras-sign-b-neon-01", 0.0f, 1000.0f},
            {"kras-sign-b-neon-02", 25.0f, 1000.0f},  {"kras-sign-b-neon-03", 50.0f, 1000.0f},
            {"kras-sign-b-neon-04", 75.0f, 1000.0f},  {"kras-sign-b-neon-05", 100.0f, 1000.0f},
            {"kras-sign-b-neon-06", 125.0f, 1000.0f}, {"kras-sign-b-neon-07", 150.0f, 1000.0f},
            {"kras-sign-b-neon-08", 175.0f, 1000.0f}, {"kras-sign-b-neon-09", 200.0f, 1000.0f},
            {"kras-sign-b-neon-10", 225.0f, 1000.0f}, {"kras-sign-b-neon-11", 250.0f, 1000.0f},
            {"kras-sign-b-neon-12", 275.0f, 1000.0f}, {"kras-sign-b-neon-13", 300.0f, 1000.0f},
            {"kras-sign-b-neon-14", 325.0f, 1000.0f}, {"kras-sign-b-neon-15", 350.0f, 1000.0f},
            {"kras-sign-b-neon-16", 375.0f, 1000.0f}, {"kras-sign-b-neon-17", 400.0f, 1000.0f},
            {"kras-sign-b-neon-18", 425.0f, 1000.0f}, {"kras-sign-b-neon-19", 450.0f, 1000.0f},
            {"kras-sign-b-neon-20", 475.0f, 1000.0f}, {"kras-sign-b-neon-21", 500.0f, 1000.0f},
            {"kras-sign-b-neon-22", 525.0f, 1000.0f}, {"kras-sign-b-neon-23", 550.0f, 1000.0f},
            {"kras-sign-b-neon-24", 575.0f, 1000.0f}, {"kras-sign-b-neon-25", 600.0f, 1000.0f},
            {"kras-sign-b-neon-26", 625.0f, 1000.0f}, {"kras-sign-b-neon-27", 650.0f, 1000.0f},
            {"kras-sign-b-neon-28", 675.0f, 1000.0f}, {"kras-sign-b-neon-29", 700.0f, 1000.0f},
            {"kras-sign-b-neon-30", 725.0f, 1000.0f}, {"kras-sign-b-neon-31", 725.0f, 1000.0f},
            {"kras-sign-b-neon-32", 850.0f, 1000.0f},
        });
    auto anim1 = make_anim("kras-sign-03-dest", 1,
                           {
                               {"kras-sign-a-neon-00", 0.0f, 1000.0f},
                               {"kras-sign-a-neon-01", 500.0f, 1000.0f},
                               {"kras-sign-a-neon-02", 200.0f, 250.0f},
                               {"kras-sign-a-neon-03", 150.0f, 200.0f},
                               {"kras-sign-a-neon-04", 100.0f, 150.0f},
                               {"kras-sign-a-neon-05", 50.0f, 100.0f},
                               {"kras-sign-a-neon-02", 650.0f, 700.0f},
                               {"kras-sign-a-neon-03", 600.0f, 650.0f},
                               {"kras-sign-a-neon-04", 550.0f, 600.0f},
                               {"kras-sign-a-neon-05", 500.0f, 550.0f},
                               {"kras-sign-a-neon-06", 0.0f, 1000.0f},
                               {"kras-sign-a-neon-07", 0.0f, 500.0f},
                           });
    auto anim2 = make_anim("kras-sign-04-dest", 2,
                           {
                               {"kras-sign-d-neon-00", 0.0f, 1000.0f},
                               {"kras-sign-d-neon-01", 25.0f, 1000.0f},
                               {"kras-sign-d-neon-02", 50.0f, 975.0f},
                               {"kras-sign-d-neon-03", 75.0f, 950.0f},
                               {"kras-sign-d-neon-04", 100.0f, 925.0f},
                               {"kras-sign-d-neon-05", 125.0f, 900.0f},
                               {"kras-sign-d-neon-06", 150.0f, 875.0f},
                               {"kras-sign-d-neon-07", 175.0f, 850.0f},
                               {"kras-sign-d-neon-08", 200.0f, 825.0f},
                               {"kras-sign-d-neon-09", 225.0f, 800.0f},
                               {"kras-sign-d-neon-10", 250.0f, 775.0f},
                               {"kras-sign-d-neon-11", 275.0f, 750.0f},
                               {"kras-sign-d-neon-12", 300.0f, 725.0f},
                               {"kras-sign-d-neon-13", 325.0f, 700.0f},
                               {"kras-sign-d-neon-14", 300.0f, 450.0f},
                               {"kras-sign-d-neon-15", 450.0f, 600.0f},
                               {"kras-sign-d-neon-16", 600.0f, 750.0f},
                           });
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::KRAS_ALPHA] =
        create_fixed_anim_array({anim0, anim1, anim2});
  }
  {
    FixedAnimDef anim1;
    anim1.tex_name = "environment-interface-screen-02-dest";
    anim1.array_idx = 1;
    anim1.color = math::Vector4<u8>{0, 0, 0, 128};
    anim1.override_size = math::Vector2<int>(64, 64);
    {
      auto& anim1_layer0 = anim1.layers.emplace_back();
      anim1_layer0.tex_name = "environment-interface-screen-02-src";
      anim1_layer0.end_time = 1200.0f;
      anim1_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim1_layer0.set_no_z_write_no_z_test();
      anim1_layer0.channel_masks[3] = false;
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::MENU_MOVIE] =
        create_fixed_anim_array({anim1});
  }
  {
    FixedAnimDef anim0;
    anim0.tex_name = "iscreen-video-dest";
    anim0.array_idx = 0;
    anim0.color = math::Vector4<u8>{0, 0, 0, 128};
    anim0.override_size = math::Vector2<int>(256, 128);
    {
      auto& anim0_layer0 = anim0.layers.emplace_back();
      anim0_layer0.tex_name = "iscreen-video-scan";
      anim0_layer0.end_time = 150.0f;
      anim0_layer0.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer0.set_no_z_write_no_z_test();
      anim0_layer0.channel_masks[3] = false;
    }
    {
      auto& anim0_layer1 = anim0.layers.emplace_back();
      anim0_layer1.tex_name = "iscreen-video-noise";
      anim0_layer1.end_time = 150.0f;
      anim0_layer1.set_blend(GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::ZERO_OR_FIXED,
                             GsAlpha::BlendMode::SOURCE, GsAlpha::BlendMode::DEST, 0);
      anim0_layer1.set_no_z_write_no_z_test();
      anim0_layer1.channel_masks[3] = false;
    }
    m_jakx_fixed_anim_array_idx[(u16)PcTextureAnimCodesJakX::MOVIE_STATIC] =
        create_fixed_anim_array({anim0});
  }
}
