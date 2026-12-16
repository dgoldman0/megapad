// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
#pragma once

// Speculative memory overlays, conflict detection, and persistent worker pool
// for Stage 8b parallel rounds (docs/multicore-simulator-plan.md section 4.8).
//
// Each speculative lane executes against dense guest regions with zero shared
// mutation: reads of unmodified bytes come straight from the dense backing,
// writes materialize a private 4 KiB page shadow on demand, and every 8-byte
// cell read before being completely overwritten by the lane itself is recorded
// in a 512-bit per-page mask. Commit checks `(read_cells & committed_writes) == 0`
// in ascending core order and applies byte-exact modified bytes from the shadow.
//
// No Python API is called anywhere in this header.

#include <atomic>
#include <condition_variable>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <functional>
#include <memory>
#include <mutex>
#include <thread>
#include <unordered_map>
#include <vector>

#include "guest_memory.h"

namespace megapad::parallel {

using Cell = std::uint64_t;
constexpr Cell CELL_MASK = ~Cell{0};
constexpr unsigned SPEC_PAGE_SHIFT = 12;
constexpr Cell SPEC_PAGE_SIZE = Cell{1} << SPEC_PAGE_SHIFT;
constexpr Cell SPEC_PAGE_MASK = SPEC_PAGE_SIZE - 1;
constexpr unsigned SPEC_PAGE_WORDS = 8;    // 512 cells / 64 bits
constexpr unsigned SPEC_PAGE_CELLS = 512;  // 4096 bytes / 8 bytes

inline Cell make_page_key(std::size_t region_idx, Cell page_offset) noexcept {
    return (static_cast<Cell>(region_idx) << 44) | (page_offset >> SPEC_PAGE_SHIFT);
}

struct SpecPage {
    Cell key = 0;
    std::uint32_t region_idx = 0;
    std::uint32_t valid_len = 0;
    Cell page_offset = 0;
    const std::uint8_t* dense_base = nullptr;
    std::uint64_t read_cells[SPEC_PAGE_WORDS]{};
    std::uint64_t write_cells[SPEC_PAGE_WORDS]{};
    std::uint8_t write_mask[SPEC_PAGE_CELLS]{};
    alignas(64) std::uint8_t data[SPEC_PAGE_SIZE]{};
    bool has_data = false;

    void reset_metadata() noexcept {
        std::memset(read_cells, 0, sizeof(read_cells));
        if (has_data) {
            std::memset(write_cells, 0, sizeof(write_cells));
            std::memset(write_mask, 0, sizeof(write_mask));
            has_data = false;
        }
    }

    bool any_reads() const noexcept {
        std::uint64_t acc = 0;
        for (unsigned w = 0; w < SPEC_PAGE_WORDS; ++w) acc |= read_cells[w];
        return acc != 0;
    }

    inline void materialize() noexcept {
        if (!has_data) {
            std::memcpy(data, dense_base, valid_len);
            has_data = true;
        }
    }

    inline void mark_read_cell(unsigned cell) noexcept {
        read_cells[(cell >> 6) & (SPEC_PAGE_WORDS - 1)] |= (std::uint64_t{1} << (cell & 63));
    }

    inline void mark_write_cell(unsigned cell) noexcept {
        write_cells[(cell >> 6) & (SPEC_PAGE_WORDS - 1)] |= (std::uint64_t{1} << (cell & 63));
    }

    // Batch-record stack reads [read_lo, read_hi) and full-cell stack writes
    // [write_lo, write_hi) in byte offsets within this 4 KiB page.
    void mark_stack_ranges(unsigned read_lo, unsigned read_hi,
                           unsigned write_lo, unsigned write_hi) noexcept {
        if (read_lo < read_hi) {
            const unsigned c0 = read_lo >> 3;
            const unsigned c1 = (read_hi + 7u) >> 3;
            const unsigned end = c1 <= SPEC_PAGE_CELLS ? c1 : SPEC_PAGE_CELLS;
            for (unsigned c = c0; c < end; ++c)
                mark_read_cell(c);
        }
        if (write_lo < write_hi) {
            const unsigned c0 = write_lo >> 3;
            const unsigned c1 = (write_hi + 7u) >> 3;
            const unsigned end = c1 <= SPEC_PAGE_CELLS ? c1 : SPEC_PAGE_CELLS;
            for (unsigned c = c0; c < end; ++c) {
                mark_write_cell(c);
                write_mask[c] = 0xFFu;
            }
        }
    }

    inline Cell read_aligned_cell(unsigned byte_off) noexcept {
        const unsigned cell = (byte_off >> 3) & (SPEC_PAGE_CELLS - 1);
        Cell value = 0;
        if (!has_data) {
            mark_read_cell(cell);
            std::memcpy(&value, dense_base + byte_off, 8);
        } else {
            if (write_mask[cell] != 0xFFu)
                mark_read_cell(cell);
            std::memcpy(&value, data + byte_off, 8);
        }
        return value;
    }

    inline void write_aligned_cell(unsigned byte_off, Cell value) noexcept {
        materialize();
        const unsigned cell = (byte_off >> 3) & (SPEC_PAGE_CELLS - 1);
        mark_write_cell(cell);
        write_mask[cell] = 0xFFu;
        std::memcpy(data + byte_off, &value, 8);
    }

    inline Cell read_span_in_page(unsigned byte_off, unsigned width) noexcept {
        if (width == 0 || byte_off >= SPEC_PAGE_SIZE)
            return 0;
        if (width == 8 && (byte_off & 7u) == 0 && byte_off <= SPEC_PAGE_SIZE - 8)
            return read_aligned_cell(byte_off);
        const unsigned limit = static_cast<unsigned>(SPEC_PAGE_SIZE - byte_off);
        const unsigned count = width <= limit ? width : limit;
        const std::uint8_t* src = has_data ? data : dense_base;
        if (!has_data) {
            const unsigned first_cell = byte_off >> 3;
            const unsigned last_cell = (byte_off + count - 1) >> 3;
            mark_read_cell(first_cell);
            if (last_cell != first_cell) mark_read_cell(last_cell);
        } else {
            for (unsigned i = 0; i < count; ++i) {
                const unsigned pos = byte_off + i;
                const unsigned cell = pos >> 3;
                if ((write_mask[cell] & (1u << (pos & 7u))) == 0)
                    mark_read_cell(cell);
            }
        }
        Cell value = 0;
        if (count == 1) {
            value = src[byte_off];
        } else if (count == 2) {
            std::uint16_t v = 0;
            std::memcpy(&v, src + byte_off, 2);
            value = v;
        } else if (count == 4) {
            std::uint32_t v = 0;
            std::memcpy(&v, src + byte_off, 4);
            value = v;
        } else if (count == 8) {
            std::memcpy(&value, src + byte_off, 8);
        } else {
            for (unsigned i = 0; i < count; ++i)
                value |= Cell(src[byte_off + i]) << (8u * i);
        }
        return value;
    }

    inline void write_span_in_page(unsigned byte_off, Cell value, unsigned width) noexcept {
        if (width == 0 || byte_off >= SPEC_PAGE_SIZE)
            return;
        if (width == 8 && (byte_off & 7u) == 0 && byte_off <= SPEC_PAGE_SIZE - 8) {
            write_aligned_cell(byte_off, value);
            return;
        }
        const unsigned limit = static_cast<unsigned>(SPEC_PAGE_SIZE - byte_off);
        const unsigned count = width <= limit ? width : limit;
        materialize();
        for (unsigned i = 0; i < count; ++i) {
            const unsigned pos = byte_off + i;
            const unsigned cell = pos >> 3;
            mark_write_cell(cell);
            write_mask[cell] |= static_cast<std::uint8_t>(1u << (pos & 7u));
            data[pos] = static_cast<std::uint8_t>(value >> (8u * i));
        }
    }
};

// Committed write-cell mask per page across all cores that have committed so
// far in the current round.
class CommittedWrites {
public:
    void clear() noexcept {
        for (std::uint32_t idx : used_)
            entries_[idx].used = false;
        used_.clear();
        map_.clear();
    }

    const std::uint64_t* find(Cell key) const noexcept {
        const auto it = map_.find(key);
        if (it == map_.end()) return nullptr;
        return entries_[it->second].words;
    }

    std::uint64_t* get_or_create(Cell key) {
        const auto it = map_.find(key);
        if (it != map_.end())
            return entries_[it->second].words;
        const std::uint32_t idx = static_cast<std::uint32_t>(used_.size());
        if (idx >= entries_.size())
            entries_.resize(entries_.size() + 16);
        Entry& e = entries_[idx];
        std::memset(e.words, 0, sizeof(e.words));
        e.used = true;
        used_.push_back(idx);
        map_.emplace(key, idx);
        return e.words;
    }

private:
    struct Entry {
        std::uint64_t words[SPEC_PAGE_WORDS]{};
        bool used = false;
    };
    std::vector<Entry> entries_;
    std::vector<std::uint32_t> used_;
    std::unordered_map<Cell, std::uint32_t> map_;
};

// Per-lane private copy-on-write memory view over dense guest regions.
class SpecMemory {
public:
    SpecMemory() {
        table_keys_.assign(64, EMPTY_KEY);
        table_vals_.assign(64, 0);
        table_mask_ = 63;
    }

    void reset(const std::vector<megapad::guest::Region>& regions,
               Cell return_floor, Cell return_empty,
               bool mpu_active, Cell mpu_base, Cell mpu_limit,
               Cell mpu_hbw_base, Cell mpu_hbw_limit) noexcept {
        regions_ = &regions;
        return_floor_ = return_floor;
        return_empty_ = return_empty;
        mpu_active_ = mpu_active;
        mpu_base_ = mpu_base;
        mpu_limit_ = mpu_limit;
        mpu_hbw_base_ = mpu_hbw_base;
        mpu_hbw_limit_ = mpu_hbw_limit;
        for (std::uint32_t i = 0; i < touched_count_; ++i) {
            pool_[i]->reset_metadata();
        }
        // Clear open-addressed hash slots only where touched.
        if (touched_count_ > 0) {
            std::fill(table_keys_.begin(), table_keys_.end(), EMPTY_KEY);
            touched_count_ = 0;
        }
        hot_data_key_ = EMPTY_KEY;
        hot_data_page_ = nullptr;
        hot_ret_key_ = EMPTY_KEY;
        hot_ret_page_ = nullptr;
        hot_ord_key_ = EMPTY_KEY;
        hot_ord_page_ = nullptr;
        hot_ord_region_base_ = 0;
        hot_ord_region_end_ = 0;
        hot_ord_region_idx_ = 0;
    }

    bool mpu_blocks(Cell address, unsigned width) const noexcept {
        if (!mpu_active_) return false;
        if (width == 0 || address > CELL_MASK - width + 1) return true;
        const Cell end = address + width;
        if (mpu_hbw_limit_ > mpu_hbw_base_ &&
            address < mpu_hbw_limit_ && end > mpu_hbw_base_)
            return true;
        if (mpu_limit_ > mpu_base_ &&
            (address < mpu_base_ || end > mpu_limit_))
            return true;
        return false;
    }

    // Locate the dense region containing [address, address + width).
    inline bool find_region(Cell address, unsigned width,
                            std::size_t& region_idx, Cell& offset) noexcept {
        if (width == 0 || address > CELL_MASK - (width - 1)) return false;
        if (hot_ord_region_end_ > hot_ord_region_base_ &&
            address >= hot_ord_region_base_ &&
            address - hot_ord_region_base_ <= hot_ord_region_end_ - hot_ord_region_base_ - width) {
            region_idx = hot_ord_region_idx_;
            offset = address - hot_ord_region_base_;
            return true;
        }
        const auto& regs = *regions_;
        for (std::size_t r = 0; r < regs.size(); ++r) {
            const auto& reg = regs[r];
            if (reg.dense == nullptr) continue;
            if (address >= reg.base && address - reg.base < reg.size &&
                width <= reg.size - (address - reg.base)) {
                hot_ord_region_idx_ = r;
                hot_ord_region_base_ = reg.base;
                hot_ord_region_end_ = reg.base + reg.size;
                region_idx = r;
                offset = address - reg.base;
                return true;
            }
        }
        return false;
    }

    SpecPage* get_page(std::size_t region_idx, Cell page_offset) {
        const Cell key = make_page_key(region_idx, page_offset);
        std::size_t slot = hash_key(key) & table_mask_;
        while (true) {
            const Cell existing = table_keys_[slot];
            if (existing == key)
                return pool_[table_vals_[slot]].get();
            if (existing == EMPTY_KEY)
                break;
            slot = (slot + 1) & table_mask_;
        }
        if ((touched_count_ + 1) * 2 >= table_keys_.size()) {
            grow_table();
            return get_page(region_idx, page_offset);
        }
        const std::uint32_t idx = touched_count_++;
        if (idx >= pool_.size())
            pool_.push_back(std::make_unique<SpecPage>());
        SpecPage* p = pool_[idx].get();
        const auto& reg = (*regions_)[region_idx];
        const Cell rem = reg.size - page_offset;
        p->key = key;
        p->region_idx = static_cast<std::uint32_t>(region_idx);
        p->page_offset = page_offset;
        p->valid_len = static_cast<std::uint32_t>(rem < SPEC_PAGE_SIZE ? rem : SPEC_PAGE_SIZE);
        p->dense_base = reg.dense + page_offset;
        p->has_data = false;
        table_keys_[slot] = key;
        table_vals_[slot] = idx;
        return p;
    }

    inline SpecPage* get_stack_page(bool is_return, Cell address, unsigned& byte_off) {
        std::size_t region_idx = 0;
        Cell offset = 0;
        if (!find_region(address, 8, region_idx, offset))
            return nullptr;
        const Cell page_offset = offset & ~SPEC_PAGE_MASK;
        const Cell key = make_page_key(region_idx, page_offset);
        byte_off = static_cast<unsigned>(offset & SPEC_PAGE_MASK);
        if (is_return) {
            if (hot_ret_key_ == key) return hot_ret_page_;
            SpecPage* p = get_page(region_idx, page_offset);
            hot_ret_key_ = key;
            hot_ret_page_ = p;
            return p;
        }
        if (hot_data_key_ == key) return hot_data_page_;
        SpecPage* p = get_page(region_idx, page_offset);
        hot_data_key_ = key;
        hot_data_page_ = p;
        return p;
    }

    inline bool resolve_stack_cell(bool is_return, Cell address, SpecPage*& page,
                                   unsigned& byte_off) {
        if ((address & 7u) != 0) return false;
        page = get_stack_page(is_return, address, byte_off);
        return page != nullptr;
    }

    // Scalar cell handle returned by SpeculativePath::ordinary().
    // Supports single-page fast path and cross-page unaligned scalars.
    struct SpecCell {
        SpecPage* p0 = nullptr;
        SpecPage* p1 = nullptr;
        unsigned off0 = 0;
        unsigned len0 = 0;

        inline Cell read(unsigned width) const noexcept {
            if (p1 == nullptr)
                return p0->read_span_in_page(off0, width);
            const Cell low = p0->read_span_in_page(off0, len0);
            const Cell high = p1->read_span_in_page(0, width - len0);
            return low | (high << (8u * len0));
        }

        inline void write(Cell value, unsigned width) const noexcept {
            if (p1 == nullptr) {
                p0->write_span_in_page(off0, value, width);
                return;
            }
            p0->write_span_in_page(off0, value, len0);
            p1->write_span_in_page(0, value >> (8u * len0), width - len0);
        }
    };

    inline bool resolve_ordinary(Cell address, unsigned width, SpecCell& out) {
        if (width == 0 || address > CELL_MASK - (width - 1)) return false;
        const Cell last = address + width - 1;
        if (address < return_empty_ && last >= return_floor_) return false;
        if (mpu_blocks(address, width)) return false;
        std::size_t region_idx = 0;
        Cell offset = 0;
        if (!find_region(address, width, region_idx, offset)) return false;
        const Cell page_offset = offset & ~SPEC_PAGE_MASK;
        const unsigned byte_off = static_cast<unsigned>(offset & SPEC_PAGE_MASK);
        const Cell key = make_page_key(region_idx, page_offset);
        SpecPage* p0 = (hot_ord_key_ == key) ? hot_ord_page_ : nullptr;
        if (p0 == nullptr) {
            p0 = get_page(region_idx, page_offset);
            hot_ord_key_ = key;
            hot_ord_page_ = p0;
        }
        if (byte_off + width <= SPEC_PAGE_SIZE) {
            out.p0 = p0;
            out.p1 = nullptr;
            out.off0 = byte_off;
            out.len0 = width;
            return true;
        }
        out.p0 = p0;
        out.p1 = get_page(region_idx, page_offset + SPEC_PAGE_SIZE);
        out.off0 = byte_off;
        out.len0 = static_cast<unsigned>(SPEC_PAGE_SIZE - byte_off);
        return true;
    }

    bool conflicts_with(const CommittedWrites& committed) const noexcept {
        for (std::uint32_t i = 0; i < touched_count_; ++i) {
            const SpecPage* p = pool_[i].get();
            if (!p->any_reads()) continue;
            const std::uint64_t* cw = committed.find(p->key);
            if (cw == nullptr) continue;
            for (unsigned w = 0; w < SPEC_PAGE_WORDS; ++w) {
                if ((p->read_cells[w] & cw[w]) != 0)
                    return true;
            }
        }
        return false;
    }

    void commit_writes(const std::vector<megapad::guest::Region>& regions,
                       CommittedWrites& committed) const {
        for (std::uint32_t i = 0; i < touched_count_; ++i) {
            const SpecPage* p = pool_[i].get();
            if (!p->has_data) continue;
            std::uint8_t* dst = regions[p->region_idx].dense + p->page_offset;
            std::uint64_t* cw = committed.get_or_create(p->key);
            for (unsigned w = 0; w < SPEC_PAGE_WORDS; ++w) {
                std::uint64_t mask = p->write_cells[w];
                if (mask == 0) continue;
                cw[w] |= mask;
                while (mask != 0) {
                    const unsigned bit = static_cast<unsigned>(__builtin_ctzll(mask));
                    mask &= mask - 1;
                    const unsigned cell = (w << 6) | bit;
                    const std::uint8_t bm = p->write_mask[cell];
                    const unsigned base = cell * 8;
                    if (bm == 0xFFu) {
                        std::memcpy(dst + base, p->data + base, 8);
                    } else {
                        for (unsigned b = 0; b < 8; ++b) {
                            if ((bm >> b) & 1u)
                                dst[base + b] = p->data[base + b];
                        }
                    }
                }
            }
        }
    }

private:
    static constexpr Cell EMPTY_KEY = ~Cell{0};

    static inline std::size_t hash_key(Cell key) noexcept {
        key ^= key >> 33;
        key *= 0xff51afd7ed558ccdULL;
        key ^= key >> 33;
        return static_cast<std::size_t>(key);
    }

    void grow_table() {
        const std::size_t next_size = table_keys_.size() * 2;
        std::vector<Cell> new_keys(next_size, EMPTY_KEY);
        std::vector<std::uint32_t> new_vals(next_size, 0);
        const std::size_t mask = next_size - 1;
        for (std::size_t i = 0; i < table_keys_.size(); ++i) {
            const Cell k = table_keys_[i];
            if (k == EMPTY_KEY) continue;
            std::size_t slot = hash_key(k) & mask;
            while (new_keys[slot] != EMPTY_KEY)
                slot = (slot + 1) & mask;
            new_keys[slot] = k;
            new_vals[slot] = table_vals_[i];
        }
        table_keys_ = std::move(new_keys);
        table_vals_ = std::move(new_vals);
        table_mask_ = mask;
    }

    const std::vector<megapad::guest::Region>* regions_ = nullptr;
    Cell return_floor_ = 0;
    Cell return_empty_ = 0;
    bool mpu_active_ = false;
    Cell mpu_base_ = 0;
    Cell mpu_limit_ = 0;
    Cell mpu_hbw_base_ = 0;
    Cell mpu_hbw_limit_ = 0;

    std::vector<std::unique_ptr<SpecPage>> pool_;
    std::uint32_t touched_count_ = 0;
    std::vector<Cell> table_keys_;
    std::vector<std::uint32_t> table_vals_;
    std::size_t table_mask_ = 0;

    Cell hot_data_key_ = EMPTY_KEY;
    SpecPage* hot_data_page_ = nullptr;
    Cell hot_ret_key_ = EMPTY_KEY;
    SpecPage* hot_ret_page_ = nullptr;
    Cell hot_ord_key_ = EMPTY_KEY;
    SpecPage* hot_ord_page_ = nullptr;
    std::size_t hot_ord_region_idx_ = 0;
    Cell hot_ord_region_base_ = 0;
    Cell hot_ord_region_end_ = 0;
};

// Persistent worker thread pool for running speculative lanes with the GIL
// released. The calling thread acts as lane 0; at most (lanes - 1) helper
// threads are spawned lazily and joined cleanly on shutdown / destruction.
class SpecPool {
public:
    SpecPool() = default;
    ~SpecPool() { shutdown(); }

    SpecPool(const SpecPool&) = delete;
    SpecPool& operator=(const SpecPool&) = delete;

    void shutdown() noexcept {
        {
            std::lock_guard<std::mutex> lock(mutex_);
            if (threads_.empty()) return;
            stopping_ = true;
            ++generation_;
        }
        cv_.notify_all();
        for (std::thread& t : threads_) {
            if (t.joinable()) t.join();
        }
        threads_.clear();
        stopping_ = false;
    }

    // Run `fn(index)` for `index` in [0, count) using at most `lanes` host
    // threads (including the caller thread).
    template <class Fn>
    void run(std::size_t count, unsigned lanes, Fn&& fn) {
        if (count == 0) return;
        if (lanes <= 1 || count == 1) {
            for (std::size_t i = 0; i < count; ++i)
                fn(i);
            return;
        }
        const unsigned helpers = static_cast<unsigned>(
            std::min<std::size_t>(lanes - 1, count - 1));
        ensure_helpers(helpers);
        next_index_.store(0, std::memory_order_relaxed);
        std::function<void(std::size_t)> wrapper = std::ref(fn);
        {
            std::lock_guard<std::mutex> lock(mutex_);
            active_count_ = count;
            active_helpers_ = helpers;
            job_ = &wrapper;
            remaining_helpers_.store(helpers, std::memory_order_release);
            ++generation_;
        }
        cv_.notify_all();

        // Calling thread executes tasks alongside helper threads.
        while (true) {
            const std::size_t idx = next_index_.fetch_add(1, std::memory_order_relaxed);
            if (idx >= count) break;
            fn(idx);
        }

        // Wait for all active helper threads to finish this batch.
        if (remaining_helpers_.load(std::memory_order_acquire) != 0) {
            std::unique_lock<std::mutex> lock(done_mutex_);
            done_cv_.wait(lock, [&] {
                return remaining_helpers_.load(std::memory_order_acquire) == 0;
            });
        }
        {
            std::lock_guard<std::mutex> lock(mutex_);
            job_ = nullptr;
        }
    }

private:
    void ensure_helpers(unsigned needed) {
        if (threads_.size() >= needed) return;
        std::lock_guard<std::mutex> lock(mutex_);
        stopping_ = false;
        while (threads_.size() < needed) {
            const unsigned id = static_cast<unsigned>(threads_.size());
            threads_.emplace_back([this, id] { worker_loop(id); });
        }
    }

    void worker_loop(unsigned id) {
        std::uint64_t seen = 0;
        while (true) {
            std::function<void(std::size_t)>* job = nullptr;
            std::size_t count = 0;
            {
                std::unique_lock<std::mutex> lock(mutex_);
                cv_.wait(lock, [&] { return stopping_ || generation_ != seen; });
                if (stopping_) return;
                seen = generation_;
                if (id >= active_helpers_ || job_ == nullptr)
                    continue;
                job = job_;
                count = active_count_;
            }
            while (true) {
                const std::size_t idx = next_index_.fetch_add(1, std::memory_order_relaxed);
                if (idx >= count) break;
                (*job)(idx);
            }
            if (remaining_helpers_.fetch_sub(1, std::memory_order_acq_rel) == 1) {
                std::lock_guard<std::mutex> done_lock(done_mutex_);
                done_cv_.notify_one();
            }
        }
    }

    std::vector<std::thread> threads_;
    std::mutex mutex_;
    std::condition_variable cv_;
    std::mutex done_mutex_;
    std::condition_variable done_cv_;
    std::uint64_t generation_ = 0;
    bool stopping_ = false;
    unsigned active_helpers_ = 0;
    std::size_t active_count_ = 0;
    std::atomic<std::size_t> next_index_{0};
    std::atomic<unsigned> remaining_helpers_{0};
    std::function<void(std::size_t)>* job_ = nullptr;
};

}  // namespace megapad::parallel
