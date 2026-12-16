// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
#pragma once

// Python's side of the audio input, shared by both extensions: the device's
// host interface, the blocks it hands back and the capture reader. Each
// backend keeps the device and passes guest memory with each access; the
// model in audio_input.h has no Python dependency.
//
// Every call that takes the device's lock releases the interpreter lock
// first. A take holds the device's lock while it writes guest memory, and on
// the simulator that write can allocate pages and so run Python code, which
// may hand the interpreter to a thread waiting for the device.

#include <pybind11/pybind11.h>

#include <chrono>
#include <cmath>
#include <memory>
#include <optional>

#include "audio_input.h"

namespace megapad::audio_input {

namespace detail {
namespace py = pybind11;

// A contiguous byte view of a bytes-like object, held for one call.
class ByteView {
public:
    explicit ByteView(py::handle object) {
        if (PyObject_GetBuffer(object.ptr(), &view_, PyBUF_SIMPLE) != 0) {
            PyErr_Clear();
            throw py::type_error("PCM must be bytes-like");
        }
    }
    ByteView(const ByteView&) = delete;
    ByteView& operator=(const ByteView&) = delete;
    ~ByteView() { PyBuffer_Release(&view_); }
    const std::uint8_t* data() const { return static_cast<const std::uint8_t*>(view_.buf); }
    std::size_t size() const { return static_cast<std::size_t>(view_.len); }

private:
    Py_buffer view_{};
};

// A wait of TIMEOUT seconds, or no bound for None.
inline std::optional<std::chrono::nanoseconds> timeout_of(py::handle timeout) {
    if (timeout.is_none())
        return std::nullopt;
    const double seconds = timeout.cast<double>();
    if (std::isnan(seconds))
        throw py::value_error("timeout must be a number of seconds");
    if (seconds <= 0)
        return std::chrono::nanoseconds(0);
    // Waits past a century take no bound at all.
    if (seconds > 3.2e9)
        return std::nullopt;
    return std::chrono::nanoseconds(static_cast<std::int64_t>(seconds * 1e9));
}

}  // namespace detail

inline void register_bindings(pybind11::module_& module) {
    namespace py = pybind11;

    py::class_<Block>(module, "AudioInputBlock", py::module_local())
        .def_property_readonly("pcm", [](const Block& block) {
            return py::bytes(reinterpret_cast<const char*>(block.pcm.data()), block.pcm.size());
        })
        .def_readonly("first", &Block::first)
        .def_readonly("frames", &Block::frames)
        .def_readonly("clock", &Block::clock)
        .def_readonly("rate", &Block::rate)
        .def_readonly("channels", &Block::channels)
        .def_readonly("ready_ns", &Block::ready_ns)
        .def_readonly("sent_ns", &Block::sent_ns)
        .def_readonly("received_ns", &Block::received_ns);

    py::class_<Capture, std::shared_ptr<Capture>>(module, "AudioCapture", py::module_local())
        .def("stop", &Capture::stop, py::call_guard<py::gil_scoped_release>())
        .def("wait_started", [](Capture& capture, py::handle timeout) {
                 const auto bound = detail::timeout_of(timeout);
                 py::gil_scoped_release unlocked;
                 return capture.wait_started(bound.value_or(std::chrono::hours(24 * 365 * 100)));
             }, py::arg("timeout"))
        .def_property_readonly("running", &Capture::running)
        .def_property_readonly("blocks", [](const Capture& c) { return c.counters().blocks; })
        .def_property_readonly("transport_dropped",
                               [](const Capture& c) { return c.counters().transport_dropped; })
        .def_property_readonly("graph_xrun", [](const Capture& c) { return c.counters().graph_xrun; })
        .def_property_readonly("restarts", [](const Capture& c) { return c.counters().restarts; })
        .def_property_readonly("clock", [](const Capture& c) -> py::object {
            const Cell clock = c.counters().clock;
            return clock == 0 ? py::object(py::none()) : py::object(py::int_(clock));
        })
        // The error that ended the reader before it was stopped, or None.
        .def_property_readonly("error", [](const Capture& c) -> py::object {
            const auto [failure, message] = c.failure();
            PyObject* kind = nullptr;
            switch (failure) {
                case Capture::Failure::NONE: return py::none();
                case Capture::Failure::TRANSPORT: kind = PyExc_OSError; break;
                case Capture::Failure::RECORD: kind = PyExc_ValueError; break;
                case Capture::Failure::CLOCKS: kind = PyExc_OverflowError; break;
                case Capture::Failure::PRODUCER: kind = PyExc_RuntimeError; break;
            }
            return py::reinterpret_borrow<py::object>(kind)(message);
        });

    py::class_<Input, std::shared_ptr<Input>> input(module, "AudioInput", py::module_local());
    input.def(py::init<>())
        .def("attach", &Input::attach, py::arg("rate"), py::arg("channels"),
             py::arg("capacity_frames"), py::call_guard<py::gil_scoped_release>())
        .def("detach", &Input::detach, py::arg("clock"),
             py::call_guard<py::gil_scoped_release>())
        // True when the queue holds the block; False when the queue bound
        // dropped it, its frames counted as lost, or CLOCK is not attached.
        .def("offer", [](Input& device, Cell clock, Cell first, py::handle pcm, Cell ready_ns) {
                 detail::ByteView bytes(pcm);
                 py::gil_scoped_release unlocked;
                 return device.offer(clock, first, bytes.data(), bytes.size(), ready_ns) ==
                        Offered::QUEUED;
             }, py::arg("clock"), py::arg("first"), py::arg("pcm"), py::arg("ready_ns"))
        .def("wait", [](Input& device, py::handle timeout) {
                 const auto bound = detail::timeout_of(timeout);
                 py::gil_scoped_release unlocked;
                 return device.wait(bound);
             }, py::arg("timeout") = py::none())
        .def("reset", &Input::reset, py::call_guard<py::gil_scoped_release>())
        // Receive a capture client's records from socket FD on a native
        // thread and offer them under a bound of QUEUE_FRAMES frames.
        .def("capture", [](std::shared_ptr<Input> device, int fd, Cell channels,
                           Cell max_block_frames, Cell queue_frames, bool timing) {
                 return std::make_shared<Capture>(std::move(device), fd, channels,
                                                  max_block_frames, queue_frames, timing);
             }, py::arg("fd"), py::kw_only(), py::arg("channels"), py::arg("max_block_frames"),
             py::arg("queue_frames"), py::arg("timing") = false)
        .def_property_readonly("attached", [](const Input& device) {
            py::gil_scoped_release unlocked;
            return device.attached();
        })
        .def_property_readonly("lost", [](const Input& device) {
            py::gil_scoped_release unlocked;
            return device.lost();
        })
        .def_property_readonly("peak_frames", [](const Input& device) {
            py::gil_scoped_release unlocked;
            return device.peak_frames();
        })
        .def_property_readonly("queued_frames", [](const Input& device) {
            py::gil_scoped_release unlocked;
            return device.queued_frames();
        })
        .def_property_readonly("last", [](const Input& device) -> py::object {
            std::optional<Block> block;
            {
                py::gil_scoped_release unlocked;
                block = device.last();
            }
            if (!block)
                return py::none();
            return py::cast(std::move(*block));
        });
    input.attr("OFFSET") = py::int_(OFFSET);
    input.attr("SIZE") = py::int_(SIZE);
    input.attr("TAKE") = py::int_(TAKE);
    input.attr("OK") = py::int_(static_cast<int>(OK));
    input.attr("EMPTY") = py::int_(static_cast<int>(EMPTY));
    input.attr("SHORT") = py::int_(static_cast<int>(SHORT));
    input.attr("ADDRESS") = py::int_(static_cast<int>(ADDRESS));
    input.attr("COMMAND") = py::int_(static_cast<int>(COMMAND));
}

}  // namespace megapad::audio_input
