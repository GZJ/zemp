/* FFmpeg decoder for miniaudio's streaming resource manager.
   SPDX-License-Identifier: GPL-3.0-or-later */
#include <libavformat/avformat.h>
#include <libavcodec/avcodec.h>
#include <libswresample/swresample.h>

typedef struct {
    ma_data_source_base base;
    ma_read_proc read;
    ma_seek_proc seek;
    ma_tell_proc tell;
    void *file;
    AVIOContext *io;
    AVFormatContext *fmt;
    AVCodecContext *codec;
    SwrContext *swr;
    AVPacket *packet;
    AVFrame *frame;
    int index, count, offset;
    float *pcm;
    unsigned capacity;
    int64_t cursor, length, target;
    bool draining;
} ff_source;

/* Use the already-open miniaudio file. Do not let a playlist or container
   cause FFmpeg to open additional files or network resources. */
static int ff_read_bytes(void *opaque, uint8_t *buf, int size)
{
    ff_source *s = opaque;
    size_t n = 0;
    ma_result rc = s->read(s->file, buf, size, &n);
    if (n) return (int)n;
    return rc == MA_AT_END || rc == MA_SUCCESS ? AVERROR_EOF : AVERROR(EIO);
}

static int64_t ff_seek_bytes(void *opaque, int64_t pos, int whence)
{
    ff_source *s = opaque;
    ma_int64 saved, result;
    whence &= ~AVSEEK_FORCE;
    if (whence == AVSEEK_SIZE) {
        if (s->tell(s->file, &saved) || s->seek(s->file, 0, ma_seek_origin_end))
            return AVERROR(EIO);
        ma_result rc = s->tell(s->file, &result);
        if (s->seek(s->file, saved, ma_seek_origin_start) || rc) return AVERROR(EIO);
    } else {
        ma_seek_origin origin;
        switch (whence) {
        case SEEK_SET: origin = ma_seek_origin_start; break;
        case SEEK_CUR: origin = ma_seek_origin_current; break;
        case SEEK_END: origin = ma_seek_origin_end; break;
        default: return AVERROR(EINVAL);
        }
        if (s->seek(s->file, pos, origin) || s->tell(s->file, &result)) return AVERROR(EIO);
    }
    return result;
}

static int ff_deny_open(AVFormatContext *ctx, AVIOContext **io, const char *url,
                        int flags, AVDictionary **opts)
{
    return AVERROR(EACCES);
}

static AVRational ff_timebase(ff_source *s)
{
    return (AVRational){1, s->codec->sample_rate};
}

/* Receive every frame before submitting the next packet, including delayed
   frames at EOF. Output stays at the input rate; miniaudio resamples it. */
static ma_result ff_fill(ff_source *s)
{
    AVStream *st = s->fmt->streams[s->index];
    for (;;) {
        int rc = avcodec_receive_frame(s->codec, s->frame);
        if (rc == AVERROR_EOF) return MA_AT_END;
        if (rc == AVERROR(EAGAIN)) {
            if (s->draining) return MA_INVALID_FILE;
            do {
                av_packet_unref(s->packet);
                rc = av_read_frame(s->fmt, s->packet);
            } while (rc >= 0 && s->packet->stream_index != s->index);
            if (rc < 0 && rc != AVERROR_EOF) return MA_IO_ERROR;
            s->draining = rc == AVERROR_EOF;
            rc = avcodec_send_packet(s->codec, s->draining ? NULL : s->packet);
            av_packet_unref(s->packet);
            if (rc < 0) return MA_INVALID_FILE;
            continue;
        }
        if (rc < 0) return MA_INVALID_FILE;
        AVFrame *f = s->frame;
        if (f->sample_rate != s->codec->sample_rate || f->format != s->codec->sample_fmt ||
            f->ch_layout.nb_channels != s->codec->ch_layout.nb_channels)
            return MA_INVALID_FILE;
        av_fast_malloc(&s->pcm, &s->capacity, (size_t)f->nb_samples * 2 * sizeof(float));
        if (!s->pcm) return MA_OUT_OF_MEMORY;
        uint8_t *out = (uint8_t *)s->pcm;
        int n = swr_convert(s->swr, &out, f->nb_samples,
                            (const uint8_t **)f->extended_data, f->nb_samples);
        if (n < 0) return MA_INVALID_FILE;
        int64_t skip = 0;
        if (s->target > 0 && f->best_effort_timestamp != AV_NOPTS_VALUE) {
            int64_t start = st->start_time == AV_NOPTS_VALUE ? 0 : st->start_time;
            int64_t frame = av_rescale_q(av_sat_sub64(f->best_effort_timestamp, start),
                                         st->time_base, ff_timebase(s));
            skip = av_sat_sub64(s->target, frame);
        }
        if (skip >= n || !n) continue;
        s->offset = skip > 0 ? (int)skip : 0;
        s->count = n;
        s->target = 0;
        return MA_SUCCESS;
    }
}

static ma_result ff_read(ma_data_source *ds, void *out, ma_uint64 frames, ma_uint64 *done)
{
    ff_source *s = ds;
    *done = 0;
    while (*done < frames) {
        if (s->offset == s->count) {
            ma_result rc = ff_fill(s);
            if (rc != MA_SUCCESS) return *done ? MA_SUCCESS : rc;
        }
        ma_uint64 n = s->count - s->offset;
        if (n > frames - *done) n = frames - *done;
        if (out) memcpy((float *)out + 2 * *done, s->pcm + 2 * s->offset, n * 2 * sizeof(float));
        s->offset += (int)n;
        *done += n;
        s->cursor += n;
    }
    return MA_SUCCESS;
}

static ma_result ff_seek(ma_data_source *ds, ma_uint64 frame)
{
    ff_source *s = ds;
    AVStream *st = s->fmt->streams[s->index];
    if (frame > INT64_MAX) return MA_INVALID_ARGS;
    int64_t ts = av_rescale_q(frame, ff_timebase(s), st->time_base);
    if (st->start_time != AV_NOPTS_VALUE) ts = av_sat_add64(ts, st->start_time);
    if (av_seek_frame(s->fmt, s->index, ts, AVSEEK_FLAG_BACKWARD) < 0)
        return MA_BAD_SEEK;
    avcodec_flush_buffers(s->codec);
    if (swr_init(s->swr) < 0) return MA_ERROR;
    s->target = s->cursor = frame;
    s->offset = s->count = 0;
    s->draining = false;
    return MA_SUCCESS;
}

static ma_result ff_format(ma_data_source *ds, ma_format *format, ma_uint32 *channels,
                           ma_uint32 *rate, ma_channel *map, size_t cap)
{
    if (format) *format = ma_format_f32;
    if (channels) *channels = 2;
    if (rate) *rate = ((ff_source *)ds)->codec->sample_rate;
    if (map) ma_channel_map_init_standard(ma_standard_channel_map_default, map, cap, 2);
    return MA_SUCCESS;
}

static ma_result ff_cursor(ma_data_source *ds, ma_uint64 *value)
{
    *value = ((ff_source *)ds)->cursor;
    return MA_SUCCESS;
}

static ma_result ff_length(ma_data_source *ds, ma_uint64 *value)
{
    *value = ((ff_source *)ds)->length;
    /* The streaming resource manager accepts zero for unknown length. */
    return MA_SUCCESS;
}

static const ma_data_source_vtable ff_vtable = {
    ff_read, ff_seek, ff_format, ff_cursor, ff_length, NULL, 0
};

static void ff_free(ff_source *s)
{
    av_free(s->pcm);
    av_packet_free(&s->packet);
    av_frame_free(&s->frame);
    swr_free(&s->swr);
    avcodec_free_context(&s->codec);
    avformat_close_input(&s->fmt);
    if (s->io) av_freep(&s->io->buffer);
    avio_context_free(&s->io);
    free(s);
}

static void ff_uninit(void *user, ma_data_source *ds, const ma_allocation_callbacks *alloc)
{
    ma_data_source_uninit(ds);
    ff_free(ds);
}

static ma_result ff_init(void *user, ma_read_proc read, ma_seek_proc seek, ma_tell_proc tell,
                         void *file, const ma_decoding_backend_config *config,
                         const ma_allocation_callbacks *alloc, ma_data_source **out)
{
    ff_source *s = calloc(1, sizeof *s);
    if (!s) return MA_OUT_OF_MEMORY;
    s->read = read;
    s->seek = seek;
    s->tell = tell;
    s->file = file;
    uint8_t *buf = av_malloc(32768);
    if (!buf) goto fail;
    s->io = avio_alloc_context(buf, 32768, 0, s, ff_read_bytes, NULL, ff_seek_bytes);
    if (!s->io) { av_free(buf); goto fail; }
    s->fmt = avformat_alloc_context();
    if (!s->fmt) goto fail;
    s->fmt->pb = s->io;
    s->fmt->flags |= AVFMT_FLAG_CUSTOM_IO;
    s->fmt->io_open = ff_deny_open;
    if (avformat_open_input(&s->fmt, NULL, NULL, NULL) < 0 ||
        avformat_find_stream_info(s->fmt, NULL) < 0) goto fail;
    const AVCodec *dec = NULL;
    s->index = av_find_best_stream(s->fmt, AVMEDIA_TYPE_AUDIO, -1, -1, &dec, 0);
    if (s->index < 0) goto fail;
    AVStream *st = s->fmt->streams[s->index];
    s->codec = avcodec_alloc_context3(dec);
    if (!s->codec || avcodec_parameters_to_context(s->codec, st->codecpar) < 0) goto fail;
    s->codec->pkt_timebase = st->time_base;
    if (avcodec_open2(s->codec, dec, NULL) < 0 || s->codec->sample_rate <= 0) goto fail;
    AVChannelLayout stereo = AV_CHANNEL_LAYOUT_STEREO;
    int rate = s->codec->sample_rate;
    if (swr_alloc_set_opts2(&s->swr, &stereo, AV_SAMPLE_FMT_FLT, rate,
                            &s->codec->ch_layout, s->codec->sample_fmt, rate, 0, NULL) < 0 ||
        swr_init(s->swr) < 0) goto fail;
    if (st->duration > 0)
        s->length = av_rescale_q(st->duration, st->time_base, ff_timebase(s));
    else if (s->fmt->duration > 0)
        s->length = av_rescale_q(s->fmt->duration, AV_TIME_BASE_Q, ff_timebase(s));
    s->frame = av_frame_alloc();
    s->packet = av_packet_alloc();
    if (!s->frame || !s->packet || ff_fill(s) != MA_SUCCESS) goto fail;
    ma_data_source_config cfg = ma_data_source_config_init();
    cfg.vtable = &ff_vtable;
    if (ma_data_source_init(&cfg, s) != MA_SUCCESS) goto fail;
    *out = s;
    return MA_SUCCESS;
fail:
    ff_free(s);
    return MA_INVALID_FILE;
}

static ma_decoding_backend_vtable ff_backend = { ff_init, NULL, NULL, NULL, ff_uninit };
static ma_decoding_backend_vtable *ff_backends[] = { &ff_backend };
static ma_resource_manager ff_manager;
