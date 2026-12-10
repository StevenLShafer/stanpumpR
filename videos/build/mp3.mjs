// How long is this clip?  Read it out of the file.
//
// The timeline is built on the measured length of each narration clip, so
// measuring has to work wherever the build runs.  Shelling out to ffprobe put
// that behind an external binary, and on this project's own laptop it failed
// in the worst way: Playwright's bundled ffmpeg carries no audio decoder at
// all, so every clip silently fell back to the assumed speaking rate and the
// timeline went on calling itself measured.
//
// An MP3's duration is not hidden, though.  The file is a run of frames, each
// with a four-byte header giving its bitrate and sampling rate, and each
// holding a fixed number of samples.  Count the frames and the duration is
// arithmetic -- exact for constant and variable bitrate alike, since every
// frame is measured on its own.  No decoding, no dependency, and it reads a
// megabyte in a few milliseconds.
//
// ISO/IEC 11172-3 (MPEG-1 Layer III) and 13818-3 (MPEG-2); the 2.5 extension
// is Thomson's, universally implemented.

// Layer III, kbps, by version then bitrate index.  Index 0 is "free" and 15 is
// reserved; both are refused.
const BITRATES = {
  1: [0, 32, 40, 48, 56, 64, 80, 96, 112, 128, 160, 192, 224, 256, 320, 0],
  2: [0, 8, 16, 24, 32, 40, 48, 56, 64, 80, 96, 112, 128, 144, 160, 0]
};

// Hz, by version then sampling-rate index.  Index 3 is reserved.
const RATES = {
  1: [44100, 48000, 32000, 0],      // MPEG-1
  2: [22050, 24000, 16000, 0],      // MPEG-2
  2.5: [11025, 12000, 8000, 0]      // MPEG-2.5
};

// Samples per Layer III frame: MPEG-1 carries two granules, MPEG-2 and 2.5 one.
const SAMPLES = { 1: 1152, 2: 576, 2.5: 576 };

// An ID3v2 tag sits in front of the audio and must not be read as frames.  Its
// size is four 7-bit bytes, big-endian, excluding the ten-byte header.
export function id3Size(buf) {
  if (buf.length < 10) return 0;
  if (buf[0] !== 0x49 || buf[1] !== 0x44 || buf[2] !== 0x33) return 0;  // "ID3"
  const size = ((buf[6] & 0x7f) << 21) | ((buf[7] & 0x7f) << 14) |
               ((buf[8] & 0x7f) << 7) | (buf[9] & 0x7f);
  const footer = (buf[5] & 0x10) ? 10 : 0;
  return 10 + size + footer;
}

// One frame header, or null if this is not one.
export function frameHeader(buf, at) {
  if (at + 4 > buf.length) return null;
  if (buf[at] !== 0xff || (buf[at + 1] & 0xe0) !== 0xe0) return null;   // sync

  const versionBits = (buf[at + 1] >> 3) & 0x03;
  const version = versionBits === 3 ? 1 : versionBits === 2 ? 2 : versionBits === 0 ? 2.5 : null;
  if (version === null) return null;                                    // reserved

  const layer = (buf[at + 1] >> 1) & 0x03;
  if (layer !== 1) return null;                                         // Layer III only

  const table = version === 1 ? 1 : 2;
  const bitrate = BITRATES[table][(buf[at + 2] >> 4) & 0x0f] * 1000;
  const rate = RATES[version][(buf[at + 2] >> 2) & 0x03];
  if (!bitrate || !rate) return null;

  const padding = (buf[at + 2] >> 1) & 0x01;
  const samples = SAMPLES[version];
  // Layer III frame length in bytes: samples/8 * bitrate / rate, plus padding.
  const length = Math.floor((samples / 8) * bitrate / rate) + padding;
  if (length < 4) return null;

  return { version, bitrate, rate, samples, length, padding };
}

// The duration in milliseconds, or null if no frame could be found: null means
// "this is not an MP3 I can read", which a caller must not mistake for zero.
export function mp3DurationMs(buf) {
  let at = id3Size(buf);
  let seconds = 0;
  let frames = 0;

  // The first sync may not be at the tag's end (a malformed tag size, junk).
  // Walk forward to the first real header, then follow the chain.
  while (at < buf.length - 4) {
    const header = frameHeader(buf, at);
    if (header) {
      seconds += header.samples / header.rate;
      frames += 1;
      at += header.length;
      continue;
    }
    if (frames > 0) {
      // A gap after real frames: a trailing tag (ID3v1, APE) or padding.  Try
      // the next byte a little way, then stop rather than scan a whole file.
      let resync = null;
      for (let probe = at + 1; probe < Math.min(at + 2048, buf.length - 4); probe += 1) {
        if (frameHeader(buf, probe)) { resync = probe; break; }
      }
      if (resync === null) break;
      at = resync;
      continue;
    }
    at += 1;
  }

  if (!frames) return null;
  return Math.round(seconds * 1000);
}
