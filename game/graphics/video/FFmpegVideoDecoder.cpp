#include <cstring>

#include "VideoDecoder.h"

#include "common/log/log.h"

extern "C" {
#include <libavcodec/avcodec.h>
#include <libavformat/avformat.h>
#include <libavutil/pixdesc.h>
}

namespace {

class FFmpegVideoDecoder : public VideoDecoder {
 public:
  ~FFmpegVideoDecoder() override { close(); }

  bool open(const std::string& file_path) {
    m_file_path = file_path;
    if (avformat_open_input(&m_format, file_path.c_str(), nullptr, nullptr) < 0) {
      lg::error("[video] failed to open {}", file_path);
      return false;
    }
    if (avformat_find_stream_info(m_format, nullptr) < 0) {
      lg::error("[video] no stream info in {}", file_path);
      return false;
    }
    const AVCodec* codec = nullptr;
    m_stream = av_find_best_stream(m_format, AVMEDIA_TYPE_VIDEO, -1, -1, &codec, 0);
    if (m_stream < 0 || !codec) {
      lg::error("[video] no decodable video stream in {}", file_path);
      return false;
    }
    const AVStream* stream = m_format->streams[m_stream];
    m_codec = avcodec_alloc_context3(codec);
    if (!m_codec || avcodec_parameters_to_context(m_codec, stream->codecpar) < 0 ||
        avcodec_open2(m_codec, codec, nullptr) < 0) {
      lg::error("[video] failed to set up the {} decoder for {}", codec->name, file_path);
      return false;
    }
    AVRational rate = m_codec->framerate;
    if (!rate.num || !rate.den) {
      rate = stream->r_frame_rate;
    }
    if (!rate.num || !rate.den) {
      rate = stream->avg_frame_rate;
    }
    if (!rate.num || !rate.den) {
      lg::error("[video] unknown frame rate in {}", file_path);
      return false;
    }
    m_frames_per_second = av_q2d(rate);
    m_packet = av_packet_alloc();
    m_frame = av_frame_alloc();
    m_frame_idx = 0;
    m_draining = false;
    return m_packet && m_frame;
  }

  int width() const override { return m_codec->width; }
  int height() const override { return m_codec->height; }
  double frames_per_second() const override { return m_frames_per_second; }

  bool next_frame(VideoFrame* out) override {
    while (true) {
      int result = avcodec_receive_frame(m_codec, m_frame);
      if (result == 0) {
        bool ok = copy_frame(out);
        av_frame_unref(m_frame);
        return ok;
      }
      if (result != AVERROR(EAGAIN) || m_draining) {
        return false;
      }
      result = av_read_frame(m_format, m_packet);
      if (result < 0) {
        m_draining = true;
        avcodec_send_packet(m_codec, nullptr);
        continue;
      }
      if (m_packet->stream_index == m_stream) {
        avcodec_send_packet(m_codec, m_packet);
      }
      av_packet_unref(m_packet);
    }
  }

  bool rewind() override {
    close();
    return open(m_file_path);
  }

 private:
  bool copy_frame(VideoFrame* out) {
    const AVPixFmtDescriptor* desc = av_pix_fmt_desc_get((AVPixelFormat)m_frame->format);
    if (!desc || desc->nb_components != 3 || desc->log2_chroma_w != 1 || desc->log2_chroma_h != 1 ||
        desc->comp[0].depth != 8 || !(desc->flags & AV_PIX_FMT_FLAG_PLANAR)) {
      lg::error("[video] unsupported pixel format {}", desc ? desc->name : "?");
      return false;
    }
    out->width = m_frame->width;
    out->height = m_frame->height;
    out->time_seconds = m_frame_idx++ / m_frames_per_second;
    copy_plane(&out->y, 0, out->width, out->height);
    copy_plane(&out->u, 1, (out->width + 1) / 2, (out->height + 1) / 2);
    copy_plane(&out->v, 2, (out->width + 1) / 2, (out->height + 1) / 2);
    return true;
  }

  void copy_plane(std::vector<u8>* out, int plane, int w, int h) {
    out->resize(w * h);
    for (int row = 0; row < h; row++) {
      memcpy(out->data() + row * w, m_frame->data[plane] + row * m_frame->linesize[plane], w);
    }
  }

  void close() {
    av_frame_free(&m_frame);
    av_packet_free(&m_packet);
    avcodec_free_context(&m_codec);
    avformat_close_input(&m_format);
  }

  std::string m_file_path;
  AVFormatContext* m_format = nullptr;
  AVCodecContext* m_codec = nullptr;
  AVPacket* m_packet = nullptr;
  AVFrame* m_frame = nullptr;
  int m_stream = -1;
  double m_frames_per_second = 0;
  s64 m_frame_idx = 0;
  bool m_draining = false;
};

}  // namespace

std::unique_ptr<VideoDecoder> open_ffmpeg_video_decoder(const std::string& file_path) {
  auto decoder = std::make_unique<FFmpegVideoDecoder>();
  if (!decoder->open(file_path)) {
    return nullptr;
  }
  return decoder;
}
