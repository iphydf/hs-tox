# Minimal static build of libavcodec for calls.
{ ffmpeg-headless, libvpx }:
ffmpeg-headless.override {
  inherit libvpx;
  withHeadlessDeps = false;
  withSmallDeps = false;
  buildAvcodec = true;
  buildAvutil = true;
  withVpx = true;
  withStatic = true;
  withShared = false;
}
