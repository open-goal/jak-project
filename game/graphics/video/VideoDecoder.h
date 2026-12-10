#pragma once

#include <memory>
#include <string>
#include <vector>

#include "common/common_types.h"

// generic video decoder interface, in case we ever want more options than ffmpeg

struct VideoFrame {
  int width = 0;
  int height = 0;
  double time_seconds = 0;
  std::vector<u8> y, u, v;
};

class VideoDecoder {
 public:
  virtual ~VideoDecoder() = default;
  virtual int width() const = 0;
  virtual int height() const = 0;
  virtual double frames_per_second() const = 0;
  // false at the end of the video, or if decoding failed
  virtual bool next_frame(VideoFrame* out) = 0;
  // restart from the first frame
  virtual bool rewind() = 0;
};

bool video_decoding_supported();

std::unique_ptr<VideoDecoder> open_video_decoder(const std::string& file_path);

void set_movie_texture_frame(std::shared_ptr<const VideoFrame> frame);
std::shared_ptr<const VideoFrame> get_movie_texture_frame();
