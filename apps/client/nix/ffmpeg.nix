# Minimal static build of libavcodec for calls.
{ ffmpeg-headless, libvpx }:
(ffmpeg-headless.override {
  inherit libvpx;
  withHeadlessDeps = false;
  withSmallDeps = false;
  buildAvcodec = true;
  buildAvutil = true;
  withVpx = true;
  withStatic = true;
  withShared = false;
}).overrideAttrs (old: {
  # Phones have their own encoders for H.264 and H.265.
  configureFlags = old.configureFlags ++ [
    "--disable-everything"
    "--enable-decoder=vp8,h264,hevc"
    "--enable-encoder=libvpx_vp8"
  ];
})
