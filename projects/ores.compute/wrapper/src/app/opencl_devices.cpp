/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 3 of the License, or (at your option) any later
 * version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
 * details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.compute.wrapper/app/opencl_devices.hpp"
#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <format>

#ifdef _WIN32
#    include <windows.h>
#else
#    include <dlfcn.h>
#endif

namespace ores::compute::wrapper::app {

namespace {

#ifdef _WIN32
#    define ORES_CL_CALL __stdcall
#else
#    define ORES_CL_CALL
#endif

// The few declarations of the OpenCL 1.2 interface the node needs, so that no build needs
// the headers of OpenCL.
using cl_handle = void*;
using get_platforms_fn = std::int32_t(ORES_CL_CALL*)(std::uint32_t, cl_handle*, std::uint32_t*);
using get_devices_fn = std::int32_t(ORES_CL_CALL*)(
    cl_handle, std::uint64_t, std::uint32_t, cl_handle*, std::uint32_t*);
using get_info_fn =
    std::int32_t(ORES_CL_CALL*)(cl_handle, std::uint32_t, std::size_t, void*, std::size_t*);

constexpr std::int32_t cl_success = 0;
constexpr std::uint32_t cl_platform_name = 0x0902;
constexpr std::uint32_t cl_device_name = 0x102B;
constexpr std::uint32_t cl_device_double_fp_config = 0x1032;
constexpr std::uint64_t cl_device_type_all = 0xFFFFFFFF;

/// The library stays loaded: a driver that has started threads does not survive its removal.
void* load_opencl() {
#ifdef _WIN32
    return reinterpret_cast<void*>(LoadLibraryA("OpenCL.dll"));
#else
    return dlopen("libOpenCL.so.1", RTLD_NOW | RTLD_LOCAL);
#endif
}

template <typename Function>
Function function_of(void* library, const char* name) {
#ifdef _WIN32
    return reinterpret_cast<Function>(GetProcAddress(reinterpret_cast<HMODULE>(library), name));
#else
    return reinterpret_cast<Function>(dlsym(library, name));
#endif
}

std::string text_of(get_info_fn get_info, cl_handle object, std::uint32_t what) {
    std::size_t size = 0;
    if (get_info(object, what, 0, nullptr, &size) != cl_success || size == 0)
        return {};
    std::string r(size, '\0');
    if (get_info(object, what, size, r.data(), nullptr) != cl_success)
        return {};
    r.resize(std::min(r.find('\0'), r.size()));
    return r;
}

}

std::expected<std::vector<opencl_device>, std::string> list_opencl_devices() {
    auto* const library = load_opencl();
    if (!library)
        return std::unexpected("This computer has no OpenCL library.");
    const auto get_platforms = function_of<get_platforms_fn>(library, "clGetPlatformIDs");
    const auto get_platform_info = function_of<get_info_fn>(library, "clGetPlatformInfo");
    const auto get_devices = function_of<get_devices_fn>(library, "clGetDeviceIDs");
    const auto get_device_info = function_of<get_info_fn>(library, "clGetDeviceInfo");
    if (!get_platforms || !get_platform_info || !get_devices || !get_device_info)
        return std::unexpected("The OpenCL library of this computer lacks a function.");

    std::uint32_t count = 0;
    if (get_platforms(0, nullptr, &count) != cl_success || count == 0)
        return std::unexpected("The OpenCL library of this computer finds no driver.");
    std::vector<cl_handle> platforms(count);
    if (get_platforms(count, platforms.data(), nullptr) != cl_success)
        return std::unexpected("The OpenCL library of this computer could not list its drivers.");

    std::vector<opencl_device> r;
    for (auto* const platform : platforms) {
        std::uint32_t found = 0;
        if (get_devices(platform, cl_device_type_all, 0, nullptr, &found) != cl_success ||
            found == 0)
            continue;
        std::vector<cl_handle> devices(found);
        if (get_devices(platform, cl_device_type_all, found, devices.data(), nullptr) != cl_success)
            continue;
        const auto platform_name = text_of(get_platform_info, platform, cl_platform_name);
        for (auto* const device : devices) {
            // ORE asks the same question before it prices in double precision.
            std::uint64_t double_config = 0;
            const bool answered = get_device_info(device,
                                                  cl_device_double_fp_config,
                                                  sizeof(double_config),
                                                  &double_config,
                                                  nullptr) == cl_success;
            r.push_back({.name = std::format("OpenCL/{}/{}",
                                             platform_name,
                                             text_of(get_device_info, device, cl_device_name)),
                         .gpu_double = answered && double_config != 0});
        }
    }
    return r;
}

std::expected<opencl_device, std::string>
find_opencl_device(const std::vector<opencl_device>& devices, std::string_view name) {
    const auto found = std::ranges::find(devices, name, &opencl_device::name);
    if (found != devices.end())
        return *found;
    std::string names;
    for (const auto& device : devices)
        names += (names.empty() ? "" : ", ") + device.name;
    return std::unexpected(std::format("This computer has no OpenCL device named {}. It has: {}.",
                                       name,
                                       names.empty() ? "none" : names));
}

}
