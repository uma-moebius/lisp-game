#include <AudioToolbox/AudioToolbox.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define CUE_COUNT 3
#define RATE 22050

static AudioQueueRef queue;
static unsigned char *pcm[CUE_COUNT];
static size_t pcm_size[CUE_COUNT];
static volatile int released;
static volatile int ready;

static unsigned long fpcr_read(void) {
  unsigned long value;
  __asm__ volatile("mrs %0, fpcr" : "=r"(value));
  return value;
}

static void fpcr_write(unsigned long value) {
  __asm__ volatile("msr fpcr, %0" :: "r"(value));
}

static unsigned long fpcr_relax(void) {
  unsigned long saved = fpcr_read();
  fpcr_write(0);
  return saved;
}

static void on_buffer(void *user, AudioQueueRef source, AudioQueueBufferRef buffer) {
  (void)user;
  released++;
  AudioQueueFreeBuffer(source, buffer);
}

static unsigned read_u32(const unsigned char *p) {
  return (unsigned)p[0] | ((unsigned)p[1] << 8) | ((unsigned)p[2] << 16) | ((unsigned)p[3] << 24);
}

static int read_wav(const char *path, unsigned char **out, size_t *out_size) {
  FILE *file = fopen(path, "rb");
  unsigned char header[12];
  unsigned format = 0, channels = 0, bits = 0, rate = 0;
  int ok = 0;
  if (!file) return 0;
  if (fread(header, 1, 12, file) != 12 || memcmp(header, "RIFF", 4) || memcmp(header + 8, "WAVE", 4)) {
    fclose(file);
    return 0;
  }
  for (;;) {
    unsigned char chunk[8];
    unsigned size;
    if (fread(chunk, 1, 8, file) != 8) break;
    size = read_u32(chunk + 4);
    if (!memcmp(chunk, "fmt ", 4)) {
      unsigned char body[16];
      if (size < 16 || fread(body, 1, 16, file) != 16) break;
      format = body[0] | (body[1] << 8);
      channels = body[2] | (body[3] << 8);
      rate = read_u32(body + 4);
      bits = body[14] | (body[15] << 8);
      if (size > 16) fseek(file, (long)(size - 16), SEEK_CUR);
    } else if (!memcmp(chunk, "data", 4)) {
      if (format != 1 || channels != 1 || bits != 16 || rate != RATE) break;
      *out = malloc(size ? size : 1);
      if (!*out || fread(*out, 1, size, file) != size) {
        free(*out);
        *out = NULL;
        break;
      }
      *out_size = size;
      ok = 1;
      break;
    } else {
      fseek(file, (long)(size + (size & 1)), SEEK_CUR);
    }
  }
  fclose(file);
  return ok;
}

int snake_audio_open(const char *directory) {
  static const char *names[CUE_COUNT] = {"eat.wav", "die.wav", "clear.wav"};
  AudioStreamBasicDescription format = {
    RATE, kAudioFormatLinearPCM,
    kAudioFormatFlagIsSignedInteger | kAudioFormatFlagIsPacked,
    2, 1, 2, 1, 16, 0
  };
  char path[4096];
  OSStatus status;
  unsigned long saved;
  int i;
  if (ready) return 1;
  for (i = 0; i < CUE_COUNT; i++) {
    snprintf(path, sizeof path, "%s/%s", directory, names[i]);
    if (!read_wav(path, &pcm[i], &pcm_size[i])) return 0;
  }
  saved = fpcr_relax();
  status = AudioQueueNewOutput(&format, on_buffer, NULL, NULL, NULL, 0, &queue);
  fpcr_write(saved);
  ready = status == noErr;
  return ready;
}

int snake_audio_play(int cue) {
  AudioQueueBufferRef buffer;
  OSStatus status;
  unsigned long saved;
  if (!ready || cue < 0 || cue >= CUE_COUNT) return -1;
  saved = fpcr_relax();
  status = AudioQueueAllocateBuffer(queue, (UInt32)pcm_size[cue], &buffer);
  if (status == noErr) {
    memcpy(buffer->mAudioData, pcm[cue], pcm_size[cue]);
    buffer->mAudioDataByteSize = (UInt32)pcm_size[cue];
    AudioQueueStop(queue, true);
    status = AudioQueueEnqueueBuffer(queue, buffer, 0, NULL);
    if (status != noErr) {
      AudioQueueFreeBuffer(queue, buffer);
    } else {
      status = AudioQueueStart(queue, NULL);
    }
  }
  fpcr_write(saved);
  return (int)status;
}

void snake_audio_close(void) {
  unsigned long saved;
  int i;
  if (!ready) return;
  ready = 0;
  saved = fpcr_relax();
  AudioQueueDispose(queue, true);
  fpcr_write(saved);
  for (i = 0; i < CUE_COUNT; i++) {
    free(pcm[i]);
    pcm[i] = NULL;
    pcm_size[i] = 0;
  }
}

int snake_audio_ready(void) { return ready; }

int snake_audio_released(void) { return released; }
