// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
#pragma once

// MegaPad's clocked PCM input, one model for the emulator and the simulator,
// and the host reader that feeds it from a capture client.
//
// The device keeps a bounded queue of captured blocks, interleaved signed
// 16-bit little-endian PCM, each with its position on the sample clock of
// the producer that offered it. A guest takes the oldest block into its own
// memory through the register window at MMIO offset 0xC40
// (docs/audio-input.md). One producer is attached at a time, and each
// attachment starts a new clock. The producer offers whole blocks; a block
// that would pass the producer's queue bound is dropped whole, and the
// device counts its frames as lost, as it counts the frames of any gap the
// producer's positions leave.
//
// The device keeps its own lock, so a producer offers blocks from a host
// thread of its own while a core takes them. A TAKE copies the block into
// guest memory through the Destination the backend passes with the access,
// which writes a span only when the whole of it lies in ordinary memory.
//
// Capture is the host reader: a thread that receives the capture client's
// records from a Unix sequenced-packet socket and offers each block to the
// device. It needs no Python lock, so it keeps receiving while a guest call
// holds one. A capture client sends each record whole with a nonblocking
// send, so a reader that stops receiving makes the client drop blocks.
//
// Nothing here depends on Python.

#include <sys/socket.h>
#include <unistd.h>
#include <fcntl.h>

#include <algorithm>
#include <array>
#include <atomic>
#include <cerrno>
#include <chrono>
#include <condition_variable>
#include <cstdint>
#include <cstring>
#include <deque>
#include <limits>
#include <memory>
#include <mutex>
#include <optional>
#include <stdexcept>
#include <string>
#include <system_error>
#include <thread>
#include <utility>
#include <vector>

namespace megapad::audio_input {

using Cell = std::uint64_t;
constexpr Cell MAX64 = std::numeric_limits<Cell>::max();

// The register window, as offsets from the MMIO aperture's base.
constexpr Cell OFFSET = 0xC40;
constexpr Cell SIZE = 64;
constexpr Cell LIMIT = OFFSET + SIZE;

// Window offsets of the registers.
constexpr Cell REG_COMMAND = 0;
constexpr Cell REG_STATUS = 1;
constexpr Cell REG_RESULT = 2;
constexpr Cell REG_DESTINATION = 8;
constexpr Cell REG_CAPACITY = 16;
constexpr Cell REG_FRAMES = 24;
constexpr Cell REG_FIRST = 32;
constexpr Cell REG_CLOCK = 40;
constexpr Cell REG_LOST = 48;
constexpr Cell REG_RATE = 56;
constexpr Cell REG_CHANNELS = 60;
constexpr Cell REG_ENCODING = 62;

constexpr std::uint8_t TAKE = 1;
// The result of the last command.
enum Result : std::uint8_t { OK = 0, EMPTY = 1, SHORT = 2, ADDRESS = 3, COMMAND = 4 };
constexpr std::uint8_t ENCODING_PCM16LE = 1;
// Status bits.
constexpr std::uint8_t STATUS_ATTACHED = 0x01;
constexpr std::uint8_t STATUS_QUEUED = 0x02;
constexpr std::uint8_t STATUS_PRESENT = 0x80;

// Whether the window holds MMIO offset OFF.
constexpr bool holds(Cell off) noexcept { return off >= OFFSET && off < LIMIT; }

// Whether the window takes an access of WIDTH bytes at window offset LOCAL:
// a scalar width, naturally aligned, wholly inside the window.
constexpr bool admits(Cell local, unsigned width) noexcept {
    return (width == 1 || width == 2 || width == 4 || width == 8) &&
           local % width == 0 && local < SIZE && width <= SIZE - local;
}

// One captured block. The transport times are the host's monotonic clock
// just before the capture client sent the block and just after the reader
// received it, when the reader observes them, and 0 otherwise.
struct Block {
    std::vector<std::uint8_t> pcm;
    Cell first = 0;
    Cell frames = 0;
    Cell clock = 0;
    std::uint32_t rate = 0;
    std::uint16_t channels = 0;
    Cell ready_ns = 0;
    Cell sent_ns = 0;
    Cell received_ns = 0;
};

// Guest memory as a TAKE writes it.
class Destination {
public:
    virtual ~Destination() = default;
    // Copy SIZE bytes to guest ADDRESS when the whole span lies in ordinary
    // memory, and return true; return false, with nothing written, when it
    // does not.
    virtual bool write(Cell address, const std::uint8_t* data, std::size_t size) = 0;
};

// What became of an offered block.
enum class Offered {
    QUEUED,    // the queue holds it
    DROPPED,   // the queue bound refused it, and its frames count as lost
    DETACHED,  // the clock is no longer attached: reset, or detached
};

class Input {
public:
    Input() { clear_locked(); }
    Input(const Input&) = delete;
    Input& operator=(const Input&) = delete;

    // ----- the guest's window ---------------------------------------------

    // WIDTH bytes at window offset LOCAL, little-endian. The caller has
    // checked the access with admits().
    Cell read(Cell local, unsigned width) {
        std::lock_guard<std::mutex> lock(mutex_);
        Cell value = 0;
        for (unsigned i = 0; i < width; ++i)
            value |= Cell{read8_locked(local + i)} << (8 * i);
        return value;
    }

    // WIDTH bytes of VALUE at window offset LOCAL, lowest address first; a
    // TAKE writes the block through MEMORY. The caller has checked the
    // access with admits().
    void write(Cell local, unsigned width, Cell value, Destination& memory) {
        std::lock_guard<std::mutex> lock(mutex_);
        for (unsigned i = 0; i < width; ++i)
            write8_locked(local + i, static_cast<std::uint8_t>(value >> (8 * i)), memory);
    }

    // ----- the producer ---------------------------------------------------

    // Attach a producer of RATE frames a second and CHANNELS interleaved
    // channels whose queue holds at most CAPACITY frames, and return its
    // new clock identifier.
    Cell attach(Cell rate, Cell channels, Cell capacity_frames) {
        if (rate == 0 || rate >= (Cell{1} << 32) || channels == 0 ||
            channels >= (Cell{1} << 16) || capacity_frames == 0)
            throw std::invalid_argument("invalid PCM format or queue capacity");
        std::lock_guard<std::mutex> lock(mutex_);
        if (active_)
            throw std::runtime_error("an audio input producer is already attached");
        if (queued_ > capacity_frames)
            throw std::invalid_argument("new queue bound is smaller than undrained input");
        if (serial_ == MAX64)
            throw std::overflow_error("audio clock identifiers exhausted");
        ++serial_;
        rate_ = static_cast<std::uint32_t>(rate);
        channels_ = static_cast<std::uint16_t>(channels);
        capacity_ = capacity_frames;
        active_ = true;
        next_ = 0;
        return serial_;
    }

    // End CLOCK's attachment. Queued blocks stay readable.
    void detach(Cell clock) {
        std::lock_guard<std::mutex> lock(mutex_);
        if (active_ && clock == serial_) {
            active_ = false;
            changed_.notify_all();
        }
    }

    // Offer BYTES of interleaved PCM16 whose first frame is FIRST on CLOCK,
    // counted from the attachment, ready at host time READY_NS. The device
    // keeps a copy. A gap since the previous block counts as lost.
    Offered offer(Cell clock, Cell first, const std::uint8_t* pcm, std::size_t bytes,
                  Cell ready_ns, Cell sent_ns = 0, Cell received_ns = 0) {
        std::lock_guard<std::mutex> lock(mutex_);
        if (!active_ || clock != serial_)
            return Offered::DETACHED;
        const Cell stride = Cell{channels_} * 2;
        const Cell frames = bytes / stride;
        if (frames == 0 || bytes % stride != 0 || first < next_ || first > MAX64 - frames)
            throw std::invalid_argument("invalid sample interval");
        lost_ += first - next_;
        next_ = first + frames;
        if (frames > capacity_ || queued_ > capacity_ - frames) {
            lost_ += frames;
            return Offered::DROPPED;
        }
        Block block;
        block.pcm.assign(pcm, pcm + bytes);
        block.first = first;
        block.frames = frames;
        block.clock = clock;
        block.rate = rate_;
        block.channels = channels_;
        block.ready_ns = ready_ns;
        block.sent_ns = sent_ns;
        block.received_ns = received_ns;
        queue_.push_back(std::move(block));
        queued_ += frames;
        peak_frames_ = std::max(peak_frames_, queued_);
        changed_.notify_all();
        return Offered::QUEUED;
    }

    // ----- the host -------------------------------------------------------

    // Wait until a block is queued or no producer is attached, at most
    // TIMEOUT when one is given; true when a block is queued.
    bool wait(std::optional<std::chrono::nanoseconds> timeout) {
        std::unique_lock<std::mutex> lock(mutex_);
        const auto ready = [this] { return !queue_.empty() || !active_; };
        if (timeout)
            changed_.wait_for(lock, *timeout, ready);
        else
            changed_.wait(lock, ready);
        return !queue_.empty();
    }

    // Drain the queue and end the attachment. Clock identifiers continue.
    void reset() {
        std::lock_guard<std::mutex> lock(mutex_);
        clear_locked();
        changed_.notify_all();
    }

    bool attached() const {
        std::lock_guard<std::mutex> lock(mutex_);
        return active_;
    }
    // Frames lost since reset, modulo 2^64.
    Cell lost() const {
        std::lock_guard<std::mutex> lock(mutex_);
        return lost_;
    }
    // The most frames the queue has held since reset.
    Cell peak_frames() const {
        std::lock_guard<std::mutex> lock(mutex_);
        return peak_frames_;
    }
    Cell queued_frames() const {
        std::lock_guard<std::mutex> lock(mutex_);
        return queued_;
    }
    // The block the last successful TAKE wrote.
    std::optional<Block> last() const {
        std::lock_guard<std::mutex> lock(mutex_);
        return last_;
    }

private:
    void clear_locked() {
        queue_.clear();
        active_ = false;
        queued_ = next_ = lost_ = peak_frames_ = 0;
        registers_.fill(0);
        registers_[REG_RESULT] = EMPTY;
        last_.reset();
    }

    std::uint8_t read8_locked(Cell local) const {
        if (local == REG_STATUS)
            return static_cast<std::uint8_t>(
                STATUS_PRESENT | (active_ ? STATUS_ATTACHED : 0) |
                (queue_.empty() ? 0 : STATUS_QUEUED));
        return registers_[local];
    }

    void write8_locked(Cell local, std::uint8_t value, Destination& memory) {
        if (local >= REG_DESTINATION && local < REG_FRAMES)
            registers_[local] = value;
        else if (local == REG_COMMAND)
            registers_[REG_RESULT] = value == TAKE ? take_locked(memory)
                                                   : std::uint8_t{COMMAND};
    }

    Cell field(Cell local) const {
        Cell value = 0;
        for (unsigned i = 0; i < 8; ++i)
            value |= Cell{registers_[local + i]} << (8 * i);
        return value;
    }
    void set_field(Cell local, Cell value, unsigned width) {
        for (unsigned i = 0; i < width; ++i)
            registers_[local + i] = static_cast<std::uint8_t>(value >> (8 * i));
    }

    // Describe the oldest block and write it to the destination registers'
    // span. A short or invalid destination leaves the block queued.
    std::uint8_t take_locked(Destination& memory) {
        set_field(REG_LOST, lost_, 8);
        if (queue_.empty())
            return EMPTY;
        const Block& block = queue_.front();
        set_field(REG_FRAMES, block.frames, 8);
        set_field(REG_FIRST, block.first, 8);
        set_field(REG_CLOCK, block.clock, 8);
        set_field(REG_RATE, block.rate, 4);
        set_field(REG_CHANNELS, block.channels, 2);
        registers_[REG_ENCODING] = ENCODING_PCM16LE;
        const Cell size = block.pcm.size();
        if (size > field(REG_CAPACITY))
            return SHORT;
        const Cell address = field(REG_DESTINATION);
        if (address > MAX64 - (size - 1) ||
            !memory.write(address, block.pcm.data(), block.pcm.size()))
            return ADDRESS;
        queued_ -= block.frames;
        last_ = std::move(queue_.front());
        queue_.pop_front();
        return OK;
    }

    mutable std::mutex mutex_;
    std::condition_variable changed_;
    std::deque<Block> queue_;
    std::array<std::uint8_t, SIZE> registers_{};
    std::optional<Block> last_;
    bool active_ = false;
    Cell serial_ = 0;
    std::uint32_t rate_ = 0;
    std::uint16_t channels_ = 0;
    Cell capacity_ = 0;
    Cell queued_ = 0;
    Cell next_ = 0;
    Cell lost_ = 0;
    Cell peak_frames_ = 0;
};

// ---------------------------------------------------------------------------
//  The host reader
// ---------------------------------------------------------------------------

// A capture client's record: this header, little-endian, then the block's
// interleaved PCM16. FIRST and the graph's xrun count are the graph's own;
// DROPPED counts the frames the client could not send.
struct RecordHeader {
    std::uint32_t graph, channels, rate, frames;
    std::uint64_t first, ready_ns, next_ns, xrun, dropped, sent_ns;
};
constexpr std::size_t RECORD_HEADER = 64;

class Capture {
public:
    // Why the reader ended before it was stopped, as Python names the
    // error's kind.
    enum class Failure { NONE, TRANSPORT, RECORD, PRODUCER, CLOCKS };

    struct Counters {
        Cell blocks = 0;             // blocks offered to the device
        Cell transport_dropped = 0;  // frames the client could not send
        Cell graph_xrun = 0;         // graph xruns reported while attached
        Cell restarts = 0;           // clocks started after the first
        Cell clock = 0;              // the current clock, 0 before the first
    };

    // Receive from socket FD, which the reader duplicates, records of
    // CHANNELS channels and at most MAX_BLOCK_FRAMES frames, and offer them
    // to INPUT under a queue bound of QUEUE_FRAMES frames. With TIMING, each
    // block carries its transport times.
    Capture(std::shared_ptr<Input> input, int fd, Cell channels, Cell max_block_frames,
            Cell queue_frames, bool timing)
        : input_(std::move(input)), channels_(channels), queue_frames_(queue_frames),
          timing_(timing) {
        if (!input_)
            throw std::invalid_argument("capture needs an audio input");
        if (channels == 0 || channels >= (Cell{1} << 16) || max_block_frames == 0 ||
            queue_frames == 0)
            throw std::invalid_argument("capture requires channels and positive storage bounds");
        const Cell room = std::numeric_limits<std::size_t>::max() - RECORD_HEADER;
        if (max_block_frames > room / 2 / channels)
            throw std::invalid_argument("capture record size overflows");
        buffer_.resize(RECORD_HEADER + static_cast<std::size_t>(max_block_frames * channels * 2));
        fd_ = ::fcntl(fd, F_DUPFD_CLOEXEC, 0);
        if (fd_ < 0)
            throw std::system_error(errno, std::generic_category(), "capture socket");
        try {
            thread_ = std::thread([this] { run(); });
        } catch (...) {
            ::close(fd_);
            fd_ = -1;
            throw;
        }
    }

    Capture(const Capture&) = delete;
    Capture& operator=(const Capture&) = delete;
    ~Capture() { stop(); }

    // Stop receiving, end the attachment and join the thread. Queued blocks
    // stay readable.
    void stop() {
        std::lock_guard<std::mutex> once(stop_mutex_);
        if (stopping_.exchange(true) && !thread_.joinable())
            return;
        if (fd_ >= 0)
            ::shutdown(fd_, SHUT_RD);
        if (thread_.joinable())
            thread_.join();
        if (fd_ >= 0) {
            ::close(fd_);
            fd_ = -1;
        }
    }

    // Wait until the first block arrives or the reader ends, at most
    // TIMEOUT; true when a block has arrived.
    bool wait_started(std::chrono::nanoseconds timeout) {
        std::unique_lock<std::mutex> lock(state_mutex_);
        state_changed_.wait_for(lock, timeout, [this] { return started_ || ended_; });
        return started_;
    }

    bool running() const {
        std::lock_guard<std::mutex> lock(state_mutex_);
        return !ended_;
    }
    Counters counters() const {
        std::lock_guard<std::mutex> lock(state_mutex_);
        return counters_;
    }
    std::pair<Failure, std::string> failure() const {
        std::lock_guard<std::mutex> lock(state_mutex_);
        return {failure_, failure_message_};
    }

private:
    static std::uint32_t le32(const std::uint8_t* p) {
        std::uint32_t v = 0;
        for (int i = 3; i >= 0; --i) v = (v << 8) | p[i];
        return v;
    }
    static std::uint64_t le64(const std::uint8_t* p) {
        std::uint64_t v = 0;
        for (int i = 7; i >= 0; --i) v = (v << 8) | p[i];
        return v;
    }
    static Cell monotonic_ns() {
        timespec now{};
        ::clock_gettime(CLOCK_MONOTONIC, &now);
        return static_cast<Cell>(now.tv_sec) * 1000000000ULL + static_cast<Cell>(now.tv_nsec);
    }

    // Receive one record into the buffer; its length, or 0 when the peer
    // closed or the reader was stopped.
    std::size_t receive(Cell& received_ns) {
        for (;;) {
            iovec part{buffer_.data(), buffer_.size()};
            msghdr message{};
            message.msg_iov = &part;
            message.msg_iovlen = 1;
            const ssize_t got = ::recvmsg(fd_, &message, 0);
            received_ns = timing_ ? monotonic_ns() : 0;
            if (got < 0) {
                if (errno == EINTR) continue;
                throw std::system_error(errno, std::generic_category(), "capture socket");
            }
            if (message.msg_flags & MSG_TRUNC)
                throw std::invalid_argument("truncated capture record");
            return static_cast<std::size_t>(got);
        }
    }

    void attach_clock(Cell rate) {
        if (counters_.clock != 0) {
            input_->detach(counters_.clock);
            std::lock_guard<std::mutex> lock(state_mutex_);
            ++counters_.restarts;
        }
        const Cell clock = input_->attach(rate, channels_, queue_frames_);
        std::lock_guard<std::mutex> lock(state_mutex_);
        counters_.clock = clock;
    }

    void run() {
        bool have_epoch = false;
        std::uint32_t epoch_graph = 0, epoch_rate = 0;
        Cell end = 0, origin = 0, previous_xrun = 0;
        Failure failure = Failure::NONE;
        std::string message;
        try {
            while (!stopping_.load()) {
                Cell received_ns = 0;
                const std::size_t got = receive(received_ns);
                if (got == 0) {
                    if (stopping_.load()) break;
                    throw std::system_error(EPIPE, std::generic_category(),
                                            "PipeWire capture closed");
                }
                if (got < RECORD_HEADER)
                    throw std::invalid_argument("truncated capture record");
                const std::uint8_t* p = buffer_.data();
                const RecordHeader h{le32(p), le32(p + 4), le32(p + 8), le32(p + 12),
                                     le64(p + 16), le64(p + 24), le64(p + 32), le64(p + 40),
                                     le64(p + 48), le64(p + 56)};
                const std::size_t pcm_bytes = got - RECORD_HEADER;
                if (h.channels != channels_ || h.rate == 0 || h.frames == 0 ||
                    pcm_bytes != Cell{h.frames} * h.channels * 2)
                    throw std::invalid_argument("invalid capture descriptor");
                const bool same = have_epoch && epoch_graph == h.graph && epoch_rate == h.rate;
                const Cell xrun_delta = same && h.xrun > previous_xrun ? h.xrun - previous_xrun : 0;
                {
                    std::lock_guard<std::mutex> lock(state_mutex_);
                    counters_.graph_xrun += xrun_delta;
                }
                // An xrun with continuous indices has no trustworthy loss
                // length. Change clocks so the guest cannot join samples
                // across the interruption.
                if (!same || h.first < end || (xrun_delta != 0 && h.first == end)) {
                    attach_clock(h.rate);
                    have_epoch = true;
                    epoch_graph = h.graph;
                    epoch_rate = h.rate;
                    origin = h.first;
                }
                previous_xrun = h.xrun;
                const std::uint8_t* pcm = p + RECORD_HEADER;
                const Cell sent_ns = timing_ ? h.sent_ns : 0;
                Offered offered = input_->offer(counters_clock(), h.first - origin, pcm, pcm_bytes,
                                                h.ready_ns, sent_ns, received_ns);
                if (offered == Offered::DETACHED) {
                    // The machine reset the device: continue on a new clock.
                    attach_clock(h.rate);
                    origin = h.first;
                    offered = input_->offer(counters_clock(), 0, pcm, pcm_bytes, h.ready_ns,
                                            sent_ns, received_ns);
                    if (offered == Offered::DETACHED)
                        throw std::runtime_error("the audio input detached the capture's new clock");
                }
                end = h.first + h.frames;
                {
                    std::lock_guard<std::mutex> lock(state_mutex_);
                    counters_.transport_dropped = h.dropped;
                    ++counters_.blocks;
                    started_ = true;
                }
                state_changed_.notify_all();
            }
        } catch (const std::system_error& error) {
            failure = Failure::TRANSPORT;
            message = error.what();
        } catch (const std::invalid_argument& error) {
            failure = Failure::RECORD;
            message = error.what();
        } catch (const std::overflow_error& error) {
            failure = Failure::CLOCKS;
            message = error.what();
        } catch (const std::exception& error) {
            failure = Failure::PRODUCER;
            message = error.what();
        }
        const Cell clock = counters_clock();
        if (clock != 0)
            input_->detach(clock);
        {
            std::lock_guard<std::mutex> lock(state_mutex_);
            if (!stopping_.load()) {
                failure_ = failure;
                failure_message_ = std::move(message);
            }
            ended_ = true;
        }
        state_changed_.notify_all();
    }

    Cell counters_clock() const {
        std::lock_guard<std::mutex> lock(state_mutex_);
        return counters_.clock;
    }

    std::shared_ptr<Input> input_;
    const Cell channels_;
    const Cell queue_frames_;
    const bool timing_;
    std::vector<std::uint8_t> buffer_;
    int fd_ = -1;
    std::atomic<bool> stopping_{false};
    std::mutex stop_mutex_;
    mutable std::mutex state_mutex_;
    std::condition_variable state_changed_;
    Counters counters_;
    bool started_ = false;
    bool ended_ = false;
    Failure failure_ = Failure::NONE;
    std::string failure_message_;
    std::thread thread_;
};

}  // namespace megapad::audio_input
