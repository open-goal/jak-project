#include "VideoDecoder.h"

#include <mutex>

namespace {
std::mutex movie_texture_mutex;
std::shared_ptr<const VideoFrame> movie_texture_frame;
}  // namespace

#ifdef OPENGOAL_FFMPEG
std::unique_ptr<VideoDecoder> open_ffmpeg_video_decoder(const std::string& file_path);
#endif

bool video_decoding_supported() {
#ifdef OPENGOAL_FFMPEG
  return true;
#else
  return false;
#endif
}

std::unique_ptr<VideoDecoder> open_video_decoder(const std::string& file_path) {
#ifdef OPENGOAL_FFMPEG
  return open_ffmpeg_video_decoder(file_path);
#else
  (void)file_path;
  return nullptr;
#endif
}

void set_movie_texture_frame(std::shared_ptr<const VideoFrame> frame) {
  std::lock_guard<std::mutex> lock(movie_texture_mutex);
  movie_texture_frame = std::move(frame);
}

std::shared_ptr<const VideoFrame> get_movie_texture_frame() {
  std::lock_guard<std::mutex> lock(movie_texture_mutex);
  return movie_texture_frame;
}
