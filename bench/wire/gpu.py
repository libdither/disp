#!/usr/bin/env python
"""Emit SPIR-V 1.3 shaders from `lib/wire/gpu_wire.disp`, validate them, and verify +
benchmark them on Vulkan CPU and GPU targets (locally or across configurable remote hosts).

Separates end-to-end invocation latency (host-to-GPU upload + compute dispatch + GPU-to-host
readback on contiguous u32 buffers) from persistent device-resident compute latency (reused
buffers, pipeline, descriptor set, and pre-recorded command buffer with fence reset).
"""

import argparse
from concurrent.futures import ThreadPoolExecutor
import ctypes
import importlib.util
import json
import math
import os
from pathlib import Path
import shlex
from statistics import median, quantiles
import struct
import subprocess
import tempfile
from time import perf_counter_ns

ROOT = Path(__file__).resolve().parents[2]
DISP = Path(os.environ.get("DISP_NATIVE") or ROOT / ".disp-cache/native/disp")

VK_PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU = 1
VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU = 2

# Exact kernel specs: (key, disp_expr, wg_x)
# Uses `gpu_emit_spirv` directly for raw-vs-verified-opt pairs so unoptimized baselines
# are not silently rewritten before emission.
KERNEL_SPECS = (
    ("sum4_left", "g_compile_spirv(gpu_kernel_sum4_left)", 64),
    ("sum4_bal", "g_compile_spirv(gpu_kernel_sum4_bal)", 64),
    ("avg_carryless", "g_compile_spirv(gpu_kernel_avg_carryless)", 64),
    ("triple_shift", "g_compile_spirv(gpu_kernel_triple_shift)", 64),
    ("triple_adds", "g_compile_spirv(gpu_kernel_triple_adds)", 64),
    ("triple_mul_loop", "gpu_emit_spirv(gpu_kernel_triple_mul_loop)", 64),
    ("triple_shift_loop", "gpu_emit_spirv(gpu_kernel_triple_shift_loop)", 64),
    ("triple_affine_opt", "gpu_emit_spirv(gpu_kernel_triple_affine_opt)", 64),
    ("iter_sqrt_raw", "gpu_emit_spirv(gpu_kernel_iter_sqrt_raw)", 256),
    ("iter_sqrt_opt", "gpu_emit_spirv(gpu_kernel_iter_sqrt_opt)", 256),
    ("iter_u32_load_raw", "gpu_emit_spirv(gpu_kernel_iter_u32_load_raw)", 256),
    ("iter_u32_load_opt", "gpu_emit_spirv(gpu_kernel_iter_u32_load_opt)", 256),
    ("dual_rcp_raw", "gpu_emit_spirv(gpu_kernel_dual_rcp_raw)", 256),
    ("dual_rcp_opt", "gpu_emit_spirv(gpu_kernel_dual_rcp_opt)", 256),
    ("straight_rle_raw", "gpu_emit_spirv(gpu_kernel_straight_rle_raw)", 256),
    ("straight_rle_opt", "gpu_emit_spirv(gpu_kernel_straight_rle_opt)", 256),
    ("const_add_loop_raw", "gpu_emit_spirv(gpu_kernel_const_add_loop_raw)", 256),
    ("const_add_loop_opt", "gpu_emit_spirv(gpu_kernel_const_add_loop_opt)", 256),
)

WG_X_BY_FILE = {f"{k}.spv": wg for k, _expr, wg in KERNEL_SPECS}


def load_vulkan_module():
    spec = importlib.util.spec_from_file_location("disp_vk", ROOT / "scripts/test-gpu-vulkan.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def make_gpu_runner(vk_mod, kind: str):
    """Instantiate a Vulkan runner supporting CPU (Lavapipe) or integrated/discrete GPUs."""
    if kind == "cpu":
        runner = vk_mod.VulkanRunner("cpu")
    else:
        class AnyGpuRunner(vk_mod.VulkanRunner):
            def __init__(self):
                self.lib = ctypes.CDLL("libvulkan.so.1")
                self._bind_fns()
                self.instance = ctypes.c_void_p()
                self.device = ctypes.c_void_p()
                self.queue = ctypes.c_void_p()
                self.cmd_pool = 0
                self.desc_pool = 0
                self.mem_props = vk_mod.VkPhysicalDeviceMemoryPropertiesBuf()
                self.has_float_controls = False
                self.denorm_preserve_f32 = False
                try:
                    app = vk_mod.VkApplicationInfo(
                        sType=vk_mod.VK_STRUCTURE_TYPE_APPLICATION_INFO,
                        pNext=None,
                        pApplicationName=b"disp-wire-gpu",
                        applicationVersion=1,
                        pEngineName=b"disp",
                        engineVersion=1,
                        apiVersion=vk_mod.VK_API_VERSION_1_1,
                    )
                    ici = vk_mod.VkInstanceCreateInfo(
                        sType=vk_mod.VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO,
                        pNext=None,
                        flags=0,
                        pApplicationInfo=ctypes.pointer(app),
                        enabledLayerCount=0,
                        ppEnabledLayerNames=None,
                        enabledExtensionCount=0,
                        ppEnabledExtensionNames=None,
                    )
                    vk_mod.vk_check(self.lib.vkCreateInstance(ctypes.byref(ici), None, ctypes.byref(self.instance)), "createInst")
                    count = ctypes.c_uint32(0)
                    vk_mod.vk_check(self.lib.vkEnumeratePhysicalDevices(self.instance, ctypes.byref(count), None), "enumCount")
                    if count.value == 0:
                        raise vk_mod.VulkanDeviceUnavailableError("No Vulkan GPU devices found")
                    devs = (ctypes.c_void_p * count.value)()
                    vk_mod.vk_check(self.lib.vkEnumeratePhysicalDevices(self.instance, ctypes.byref(count), devs), "enumPhys")
                    chosen = None
                    chosen_name = ""
                    for d in devs:
                        props = vk_mod.VkPhysicalDevicePropertiesBuf()
                        self.lib.vkGetPhysicalDeviceProperties(d, ctypes.byref(props))
                        if props.deviceType in (VK_PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU, VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU):
                            chosen = d
                            chosen_name = props.deviceName.decode("utf-8", "replace")
                            break
                    if chosen is None:
                        raise vk_mod.VulkanDeviceUnavailableError("No integrated/discrete Vulkan GPU found")
                    self.phys = chosen
                    self.device_name = chosen_name
                    qcount = ctypes.c_uint32(0)
                    self.lib.vkGetPhysicalDeviceQueueFamilyProperties(self.phys, ctypes.byref(qcount), None)
                    qprops = (vk_mod.VkQueueFamilyProperties * qcount.value)()
                    self.lib.vkGetPhysicalDeviceQueueFamilyProperties(self.phys, ctypes.byref(qcount), qprops)
                    self.q_family = next(
                        (idx for idx, qp in enumerate(qprops) if qp.queueFlags & vk_mod.VK_QUEUE_COMPUTE_BIT),
                        None,
                    )
                    if self.q_family is None:
                        raise RuntimeError("No compute queue family")
                    self.lib.vkGetPhysicalDeviceMemoryProperties(self.phys, ctypes.byref(self.mem_props))
                    prio = ctypes.c_float(1.0)
                    qci = vk_mod.VkDeviceQueueCreateInfo(
                        sType=vk_mod.VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO,
                        pNext=None,
                        flags=0,
                        queueFamilyIndex=self.q_family,
                        queueCount=1,
                        pQueuePriorities=ctypes.pointer(prio),
                    )
                    dci = vk_mod.VkDeviceCreateInfo(
                        sType=vk_mod.VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO,
                        pNext=None,
                        flags=0,
                        queueCreateInfoCount=1,
                        pQueueCreateInfos=ctypes.pointer(qci),
                        enabledLayerCount=0,
                        ppEnabledLayerNames=None,
                        enabledExtensionCount=0,
                        ppEnabledExtensionNames=None,
                    )
                    vk_mod.vk_check(self.lib.vkCreateDevice(self.phys, ctypes.byref(dci), None, ctypes.byref(self.device)), "createDev")
                    self.lib.vkGetDeviceQueue(self.device, self.q_family, 0, ctypes.byref(self.queue))
                    cpci = vk_mod.VkCommandPoolCreateInfo(
                        sType=vk_mod.VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO,
                        pNext=None,
                        flags=vk_mod.VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT,
                        queueFamilyIndex=self.q_family,
                    )
                    cp = ctypes.c_uint64(0)
                    vk_check_fn = vk_mod.vk_check
                    vk_check_fn(self.lib.vkCreateCommandPool(self.device, ctypes.byref(cpci), None, ctypes.byref(cp)), "createCmdPool")
                    self.cmd_pool = cp.value
                    ps = vk_mod.VkDescriptorPoolSize(type=vk_mod.VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, descriptorCount=256)
                    dpci = vk_mod.VkDescriptorPoolCreateInfo(
                        sType=vk_mod.VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO,
                        pNext=None,
                        flags=0,
                        maxSets=64,
                        poolSizeCount=1,
                        pPoolSizes=ctypes.pointer(ps),
                    )
                    dp = ctypes.c_uint64(0)
                    vk_check_fn(self.lib.vkCreateDescriptorPool(self.device, ctypes.byref(dpci), None, ctypes.byref(dp)), "createDescPool")
                    self.desc_pool = dp.value
                except Exception:
                    self.close()
                    raise

        runner = AnyGpuRunner()

    # Bind extra reset/free helpers so descriptors and fences can be reused cleanly.
    c_v = ctypes.c_void_p
    c_u32 = ctypes.c_uint32
    c_u64 = ctypes.c_uint64
    c_i32 = ctypes.c_int32
    for name, restype, argtypes in [
        ("vkResetFences", c_i32, [c_v, c_u32, ctypes.POINTER(c_u64)]),
        ("vkResetDescriptorPool", c_i32, [c_v, c_u64, c_u32]),
        ("vkFreeCommandBuffers", None, [c_v, c_u64, c_u32, ctypes.POINTER(c_v)]),
    ]:
        fn = getattr(runner.lib, name)
        fn.restype = restype
        fn.argtypes = argtypes
    return runner


class PersistentKernel:
    """Device-resident single-stage compute kernel with reusable buffers, pipeline, and command buffer."""

    def __init__(self, vk_mod, runner, spv_path: Path, buffers: list[list[int]], scalars: list[int], dispatch: tuple[int, int, int]):
        self.vk = vk_mod
        self.r = runner
        self.buffers = buffers
        self.allocs: list[tuple[int, int, int]] = []
        self.shader = 0
        self.dsl = 0
        self.play = 0
        self.pipe = 0
        self.fence = 0
        self.cb = ctypes.c_void_p()
        try:
            for words in buffers:
                self.allocs.append(runner._alloc_buffer(words))
            spv_bytes = spv_path.read_bytes()
            spv_words = (ctypes.c_uint32 * (len(spv_bytes) // 4)).from_buffer_copy(spv_bytes)
            smci = vk_mod.VkShaderModuleCreateInfo(
                sType=vk_mod.VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
                pNext=None, flags=0, codeSize=len(spv_bytes), pCode=spv_words,
            )
            sm = ctypes.c_uint64(0)
            vk_mod.vk_check(runner.lib.vkCreateShaderModule(runner.device, ctypes.byref(smci), None, ctypes.byref(sm)), "createShader")
            self.shader = sm.value

            nb = len(buffers)
            binds = (vk_mod.VkDescriptorSetLayoutBinding * nb)(*[
                vk_mod.VkDescriptorSetLayoutBinding(
                    binding=i, descriptorType=vk_mod.VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
                    descriptorCount=1, stageFlags=vk_mod.VK_SHADER_STAGE_COMPUTE_BIT, pImmutableSamplers=None,
                )
                for i in range(nb)
            ])
            dslci = vk_mod.VkDescriptorSetLayoutCreateInfo(
                sType=vk_mod.VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO,
                pNext=None, flags=0, bindingCount=nb, pBindings=binds,
            )
            dsl = ctypes.c_uint64(0)
            vk_mod.vk_check(runner.lib.vkCreateDescriptorSetLayout(runner.device, ctypes.byref(dslci), None, ctypes.byref(dsl)), "createDSL")
            self.dsl = dsl.value

            pc_range = vk_mod.VkPushConstantRange(stageFlags=vk_mod.VK_SHADER_STAGE_COMPUTE_BIT, offset=0, size=len(scalars) * 4)
            dsl_arr = ctypes.c_uint64(self.dsl)
            plci = vk_mod.VkPipelineLayoutCreateInfo(
                sType=vk_mod.VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO,
                pNext=None, flags=0, setLayoutCount=1, pSetLayouts=ctypes.pointer(dsl_arr),
                pushConstantRangeCount=1 if scalars else 0,
                pPushConstantRanges=ctypes.pointer(pc_range) if scalars else None,
            )
            pl = ctypes.c_uint64(0)
            vk_mod.vk_check(runner.lib.vkCreatePipelineLayout(runner.device, ctypes.byref(plci), None, ctypes.byref(pl)), "createPL")
            self.play = pl.value

            cpci = vk_mod.VkComputePipelineCreateInfo(
                sType=vk_mod.VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO,
                pNext=None, flags=0,
                stage=vk_mod.VkPipelineShaderStageCreateInfo(
                    sType=vk_mod.VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,
                    pNext=None, flags=0, stage=vk_mod.VK_SHADER_STAGE_COMPUTE_BIT,
                    module=self.shader, pName=b"main", pSpecializationInfo=None,
                ),
                layout=self.play, basePipelineHandle=0, basePipelineIndex=-1,
            )
            pipe = ctypes.c_uint64(0)
            vk_mod.vk_check(runner.lib.vkCreateComputePipelines(runner.device, 0, 1, ctypes.byref(cpci), None, ctypes.byref(pipe)), "createPipe")
            self.pipe = pipe.value

            ds_dsl = ctypes.c_uint64(self.dsl)
            dsai = vk_mod.VkDescriptorSetAllocateInfo(
                sType=vk_mod.VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO,
                pNext=None, descriptorPool=runner.desc_pool, descriptorSetCount=1, pSetLayouts=ctypes.pointer(ds_dsl),
            )
            dset = ctypes.c_uint64(0)
            vk_mod.vk_check(runner.lib.vkAllocateDescriptorSets(runner.device, ctypes.byref(dsai), ctypes.byref(dset)), "allocDSet")
            binfos = [vk_mod.VkDescriptorBufferInfo(buffer=self.allocs[i][0], offset=0, range=vk_mod.VK_WHOLE_SIZE) for i in range(nb)]
            writes = (vk_mod.VkWriteDescriptorSet * nb)(*[
                vk_mod.VkWriteDescriptorSet(
                    sType=vk_mod.VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET,
                    pNext=None, dstSet=dset.value, dstBinding=i, dstArrayElement=0,
                    descriptorCount=1, descriptorType=vk_mod.VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
                    pImageInfo=None, pBufferInfo=ctypes.pointer(binfos[i]), pTexelBufferView=None,
                )
                for i in range(nb)
            ])
            runner.lib.vkUpdateDescriptorSets(runner.device, nb, writes, 0, None)

            cbai = vk_mod.VkCommandBufferAllocateInfo(
                sType=vk_mod.VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO,
                pNext=None, commandPool=runner.cmd_pool, level=0, commandBufferCount=1,
            )
            vk_mod.vk_check(runner.lib.vkAllocateCommandBuffers(runner.device, ctypes.byref(cbai), ctypes.byref(self.cb)), "allocCmd")
            # flags=0 allows repeated submission without re-recording.
            cbbi = vk_mod.VkCommandBufferBeginInfo(
                sType=vk_mod.VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO,
                pNext=None, flags=0, pInheritanceInfo=None,
            )
            vk_mod.vk_check(runner.lib.vkBeginCommandBuffer(self.cb, ctypes.byref(cbbi)), "beginCmd")
            runner.lib.vkCmdBindPipeline(self.cb, vk_mod.VK_PIPELINE_BIND_POINT_COMPUTE, self.pipe)
            runner.lib.vkCmdBindDescriptorSets(
                self.cb, vk_mod.VK_PIPELINE_BIND_POINT_COMPUTE, self.play, 0, 1, ctypes.byref(ctypes.c_uint64(dset.value)), 0, None
            )
            if scalars:
                pc_arr = (ctypes.c_uint32 * len(scalars))(*(v & 0xFFFFFFFF for v in scalars))
                runner.lib.vkCmdPushConstants(self.cb, self.play, vk_mod.VK_SHADER_STAGE_COMPUTE_BIT, 0, len(scalars) * 4, pc_arr)
            gx, gy, gz = dispatch
            runner.lib.vkCmdDispatch(self.cb, gx, gy, gz)
            host_mb = vk_mod.VkMemoryBarrier(
                sType=vk_mod.VK_STRUCTURE_TYPE_MEMORY_BARRIER, pNext=None,
                srcAccessMask=vk_mod.VK_ACCESS_SHADER_WRITE_BIT, dstAccessMask=vk_mod.VK_ACCESS_HOST_READ_BIT,
            )
            runner.lib.vkCmdPipelineBarrier(
                self.cb, vk_mod.VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, vk_mod.VK_PIPELINE_STAGE_HOST_BIT,
                0, 1, ctypes.byref(host_mb), 0, None, 0, None,
            )
            vk_mod.vk_check(runner.lib.vkEndCommandBuffer(self.cb), "endCmd")

            fci = vk_mod.VkFenceCreateInfo(sType=vk_mod.VK_STRUCTURE_TYPE_FENCE_CREATE_INFO, pNext=None, flags=0)
            fh = ctypes.c_uint64(0)
            vk_mod.vk_check(runner.lib.vkCreateFence(runner.device, ctypes.byref(fci), None, ctypes.byref(fh)), "createFence")
            self.fence = fh.value
        except Exception:
            self.close()
            raise

    def dispatch_ns(self) -> int:
        f = ctypes.c_uint64(self.fence)
        si = self.vk.VkSubmitInfo(
            sType=self.vk.VK_STRUCTURE_TYPE_SUBMIT_INFO, pNext=None,
            waitSemaphoreCount=0, pWaitSemaphores=None, pWaitDstStageMask=None,
            commandBufferCount=1, pCommandBuffers=ctypes.pointer(self.cb),
            signalSemaphoreCount=0, pSignalSemaphores=None,
        )
        t0 = perf_counter_ns()
        self.vk.vk_check(self.r.lib.vkQueueSubmit(self.r.queue, 1, ctypes.byref(si), self.fence), "vkQueueSubmit")
        self.vk.vk_check(self.r.lib.vkWaitForFences(self.r.device, 1, ctypes.byref(f), 1, 5_000_000_000), "vkWaitForFences")
        dt = perf_counter_ns() - t0
        self.vk.vk_check(self.r.lib.vkResetFences(self.r.device, 1, ctypes.byref(f)), "vkResetFences")
        return dt

    def end_to_end_ns(
        self, in_bufs: list[tuple[int, ctypes.Array, int]], out_index: int, out_dst: ctypes.Array, out_bytes: int
    ) -> int:
        f = ctypes.c_uint64(self.fence)
        si = self.vk.VkSubmitInfo(
            sType=self.vk.VK_STRUCTURE_TYPE_SUBMIT_INFO, pNext=None,
            waitSemaphoreCount=0, pWaitSemaphores=None, pWaitDstStageMask=None,
            commandBufferCount=1, pCommandBuffers=ctypes.pointer(self.cb),
            signalSemaphoreCount=0, pSignalSemaphores=None,
        )
        ptr = ctypes.c_void_p()
        _obuf, omem, _onb = self.allocs[out_index]
        t0 = perf_counter_ns()
        for bi, src_arr, nbytes in in_bufs:
            _ibuf, imem, _inb = self.allocs[bi]
            self.vk.vk_check(
                self.r.lib.vkMapMemory(self.r.device, imem, 0, self.vk.VK_WHOLE_SIZE, 0, ctypes.byref(ptr)),
                "vkMapMemory(in)",
            )
            ctypes.memmove(ptr.value, src_arr, nbytes)
            self.r.lib.vkUnmapMemory(self.r.device, imem)
        self.vk.vk_check(self.r.lib.vkQueueSubmit(self.r.queue, 1, ctypes.byref(si), self.fence), "vkQueueSubmit")
        self.vk.vk_check(self.r.lib.vkWaitForFences(self.r.device, 1, ctypes.byref(f), 1, 5_000_000_000), "vkWaitForFences")
        self.vk.vk_check(
            self.r.lib.vkMapMemory(self.r.device, omem, 0, self.vk.VK_WHOLE_SIZE, 0, ctypes.byref(ptr)),
            "vkMapMemory(out)",
        )
        ctypes.memmove(out_dst, ptr.value, out_bytes)
        self.r.lib.vkUnmapMemory(self.r.device, omem)
        dt = perf_counter_ns() - t0
        self.vk.vk_check(self.r.lib.vkResetFences(self.r.device, 1, ctypes.byref(f)), "vkResetFences")
        return dt

    def read_output(self, buf_index: int) -> list[int]:
        _buf, mem, _nb = self.allocs[buf_index]
        return self.r._read_buffer(mem, len(self.buffers[buf_index]))

    def close(self) -> None:
        if self.r.device:
            self.r.lib.vkDeviceWaitIdle(self.r.device)
        if self.cb:
            self.r.lib.vkFreeCommandBuffers(self.r.device, self.r.cmd_pool, 1, ctypes.byref(self.cb))
            self.cb = ctypes.c_void_p()
        if self.fence:
            self.r.lib.vkDestroyFence(self.r.device, self.fence, None)
            self.fence = 0
        if self.pipe:
            self.r.lib.vkDestroyPipeline(self.r.device, self.pipe, None)
            self.pipe = 0
        if self.play:
            self.r.lib.vkDestroyPipelineLayout(self.r.device, self.play, None)
            self.play = 0
        if self.dsl:
            self.r.lib.vkDestroyDescriptorSetLayout(self.r.device, self.dsl, None)
            self.dsl = 0
        if self.shader:
            self.r.lib.vkDestroyShaderModule(self.r.device, self.shader, None)
            self.shader = 0
        for buf, mem, _ in self.allocs:
            self.r.lib.vkDestroyBuffer(self.r.device, buf, None)
            self.r.lib.vkFreeMemory(self.r.device, mem, None)
        self.allocs.clear()


def require_equal(actual, expected, label: str) -> None:
    if actual != expected:
        raise RuntimeError(f"GPU verification mismatch: {label}")


def make_inputs(n: int) -> tuple[list[int], list[int], list[int], list[int]]:
    edges = [
        0, 1, 2, 7, 42,
        0x3F800000, 0x40000000, 0x40400000, 0x40800000,
        0x55555555, 0xAAAAAAAA, 0x7F7FFFFF, 0x7F800000, 0x7FC00000,
        0x7FFFFFFF, 0x80000000, 0xBF800000, 0xFFFFFFFE, 0xFFFFFFFF,
    ]
    a, b, c, d = [0] * n, [0] * n, [0] * n, [0] * n
    s = 0x9E3779B97F4A7C15
    for i in range(n):
        if i < len(edges):
            v = edges[i]
            a[i], b[i], c[i], d[i] = (
                v,
                edges[(i * 3 + 1) % len(edges)],
                edges[(i * 5 + 2) % len(edges)],
                edges[(i * 7 + 3) % len(edges)],
            )
        else:
            s = (s * 6364136223846793005 + 1442695040888963407) & 0xFFFFFFFFFFFFFFFF
            a[i], b[i] = (s >> 32) & 0xFFFFFFFF, s & 0xFFFFFFFF
            s = (s * 6364136223846793005 + 1442695040888963407) & 0xFFFFFFFFFFFFFFFF
            c[i], d[i] = (s >> 32) & 0xFFFFFFFF, s & 0xFFFFFFFF
    return a, b, c, d


def f32_rcp_u32(w: int) -> int:
    """Exact 0-ULP IEEE-754 binary32 reciprocal matching `lib/gpu/f32.disp` and `spirv.disp`."""
    w &= 0xFFFFFFFF
    sgn = w & 0x80000000
    ax = w & 0x7FFFFFFF
    if ax == 0:
        return sgn | 0x7F800000
    if ax == 0x7F800000:
        return sgn
    if ax > 0x7F800000:
        return 0x7FC00000
    e_raw = ax >> 23
    if e_raw == 0:
        # Subnormal: 1 / (ax * 2^-149) = 2^149 / ax -> overflows to Inf unless ax >= 2^21.
        if ax < 0x00200000:
            return sgn | 0x7F800000
        sh = 24 - ax.bit_length()
        m = ax << sh
        e_unb = -126 - sh
    else:
        m = 0x00800000 | (ax & 0x007FFFFF)
        e_unb = e_raw - 127
    # Value is m * 2^(e_unb - 23). Reciprocal is (2^46 / m) * 2^(-e_unb - 23).
    # Compute q = floor(2^47 / m) if m == 2^23 else floor(2^47 / m), then normalize to 24-bit significand.
    if m == 0x00800000:
        exp_out = 127 - e_unb
        if exp_out >= 255:
            return sgn | 0x7F800000
        if exp_out <= 0:
            shift = 1 - exp_out
            return sgn | (0x00800000 >> shift)
        return sgn | (exp_out << 23)
    # m in (2^23, 2^24): 2^23 < 2^47 / m < 2^24, so biased exponent is 126 - e_unb.
    exp_out = 126 - e_unb
    num = 1 << 47
    q, rem = divmod(num, m)
    if exp_out >= 255:
        return sgn | 0x7F800000
    if exp_out > 0:
        # Round-to-nearest-even: compare 2*rem against m.
        rem2 = rem << 1
        if rem2 > m or (rem2 == m and (q & 1)):
            q += 1
            if q == 0x01000000:
                q >>= 1
                exp_out += 1
                if exp_out >= 255:
                    return sgn | 0x7F800000
        return sgn | (exp_out << 23) | (q & 0x007FFFFF)
    # Subnormal output: shift right by (1 - exp_out) bits with exact remainder.
    shift = 1 - exp_out
    if shift >= 26:
        return sgn
    low_mask = (1 << shift) - 1
    q_sub = q >> shift
    r_sub = ((q & low_mask) * m) + rem
    half = m << (shift - 1)
    if r_sub > half or (r_sub == half and (q_sub & 1)):
        q_sub += 1
    return sgn | q_sub


def f32_sqrt_u32(w: int) -> int:
    """Exact 0-ULP IEEE-754 binary32 square root matching `lib/gpu/f32.disp` and `spirv.disp`."""
    w &= 0xFFFFFFFF
    if w in (0, 0x80000000, 0x7F800000):
        return w
    if w > 0x7F800000:
        return 0x7FC00000
    e_raw = w >> 23
    if e_raw == 0:
        sh = 24 - w.bit_length()
        m = w << sh
        e = -126 - sh
    else:
        m = 0x00800000 | (w & 0x007FFFFF)
        e = e_raw - 127
    # Value is m * 2^(e - 23), with 2^23 <= m < 2^24.
    if e & 1:
        m <<= 1
        e -= 1
    # Now e is even, 2^23 <= m < 2^25. Scale by 2^25 so sqrt(m * 2^25) has 25 bits (24 + half-ULP guard).
    s = m << 25
    q = math.isqrt(s)
    # Exact tie (q odd and q^2 == s) is impossible because s is even while q^2 is odd.
    sig = (q + 1) >> 1
    exp_out = (e >> 1) + 127
    if sig == 0x01000000:
        sig >>= 1
        exp_out += 1
    return (exp_out << 23) | (sig & 0x007FFFFF)


def triple_loop_ref(v: int, iters: int) -> int:
    a, b, rem, x = 3, 1, iters & 0xFFFFFFFF, v & 0xFFFFFFFF
    while rem:
        if rem & 1:
            x = (x * a + b) & 0xFFFFFFFF
        b = (a * b + b) & 0xFFFFFFFF
        a = (a * a) & 0xFFFFFFFF
        rem >>= 1
    return x


def iter_sqrt_ref(v: int, iters: int) -> int:
    sv = f32_sqrt_u32(v)
    x = 1
    for _ in range(iters):
        x = (((x + sv) & 0xFFFFFFFF) ^ (x >> 7)) & 0xFFFFFFFF
    return x


def iter_u32_load_ref(v: int, iters: int) -> int:
    v &= 0xFFFFFFFF
    x = 1
    for _ in range(iters):
        x = (((x + v) & 0xFFFFFFFF) ^ (x >> 5)) & 0xFFFFFFFF
    return x


def dual_rcp_ref(v: int, iters: int) -> tuple[int, int]:
    if iters == 0:
        return (0, 0)
    rv = f32_rcp_u32(v)
    last = (iters - 1) & 0xFFFFFFFF
    return ((rv + last) & 0xFFFFFFFF, (rv ^ last) & 0xFFFFFFFF)


def straight_rle_ref(v: int) -> tuple[int, int]:
    rv = f32_rcp_u32(v)
    return ((rv + 1) & 0xFFFFFFFF, (rv ^ 2) & 0xFFFFFFFF)


CONST_ADD_STEP = (2 * 4 + 17 + f32_rcp_u32(0x40400000)) & 0xFFFFFFFF


def const_add_loop_ref(v: int, iters: int) -> int:
    return (v + CONST_ADD_STEP * iters) & 0xFFFFFFFF


def summarize_deltas(a_ns: list[int], b_ns: list[int], deltas: list[int], elements: int) -> dict:
    q1, q2, q3 = quantiles(deltas, n=4) if len(deltas) >= 4 else (min(deltas), median(deltas), max(deltas))
    a_med = median(a_ns) / 1e6
    b_med = median(b_ns) / 1e6
    return {
        "elements": elements,
        "pairs": len(deltas),
        "b_wins": sum(1 for d in deltas if d > 0),
        "a_median_ms": round(a_med, 4),
        "b_median_ms": round(b_med, 4),
        "speedup": round(a_med / b_med, 3) if b_med > 0 else 0.0,
        "median_delta_ms": round(median(deltas) / 1e6, 4),
        "quartiles_delta_ms": [round(q1 / 1e6, 4), round(q2 / 1e6, 4), round(q3 / 1e6, 4)],
        "raw_deltas_ns": deltas,
    }


def verify_and_bench_worker(spv_dir: Path, kind: str, bench_n: int, pairs: int, loop_iters: int) -> dict:
    vk_mod = load_vulkan_module()
    runner = make_gpu_runner(vk_mod, kind)
    try:
        # 1. Exact bit-for-bit verification on 1024 edge + pseudorandom inputs across all 18 shaders.
        n = 1024
        a, b, c, d = make_inputs(n)
        zeros = [0] * n

        def run_verified_all(name: str, bufs: list[list[int]], scalars: list[int]) -> list[list[int]]:
            elem_count = len(bufs[0])
            wg = WG_X_BY_FILE[name]
            groups = (elem_count + wg - 1) // wg
            res = runner.run_stages(
                [{"spv_path": spv_dir / name, "bindings": list(range(len(bufs))), "scalars": scalars, "dispatch": (groups, 1, 1)}],
                bufs,
            )
            vk_mod.vk_check(runner.lib.vkResetDescriptorPool(runner.device, runner.desc_pool, 0), "resetDescPool")
            return res

        def run_verified(name: str, bufs: list[list[int]], scalars: list[int], out_idx: int) -> list[int]:
            return run_verified_all(name, bufs, scalars)[out_idx]

        exp_sum4 = [(a[i] + b[i] + c[i] + d[i]) & 0xFFFFFFFF for i in range(n)]
        require_equal(run_verified("sum4_left.spv", [a, b, c, d, zeros], [n], 4), exp_sum4, f"{kind}: sum4_left")
        require_equal(run_verified("sum4_bal.spv", [a, b, c, d, zeros], [n], 4), exp_sum4, f"{kind}: sum4_bal")

        exp_avg = [(a[i] + b[i]) >> 1 for i in range(n)]
        require_equal(run_verified("avg_carryless.spv", [a, b, zeros], [n], 2), exp_avg, f"{kind}: avg_carryless")

        exp_t3 = [(a[i] * 3) & 0xFFFFFFFF for i in range(n)]
        require_equal(run_verified("triple_shift.spv", [a, zeros], [n], 1), exp_t3, f"{kind}: triple_shift")
        require_equal(run_verified("triple_adds.spv", [a, zeros], [n], 1), exp_t3, f"{kind}: triple_adds")

        exp_loop8 = [triple_loop_ref(v, 8) for v in a]
        require_equal(run_verified("triple_mul_loop.spv", [a, zeros], [n, 8], 1), exp_loop8, f"{kind}: triple_mul_loop(8)")
        require_equal(run_verified("triple_shift_loop.spv", [a, zeros], [n, 8], 1), exp_loop8, f"{kind}: triple_shift_loop(8)")
        require_equal(run_verified("triple_affine_opt.spv", [a, zeros], [n, 8], 1), exp_loop8, f"{kind}: triple_affine_opt(8)")
        require_equal(run_verified("triple_affine_opt.spv", [a, zeros], [n, 0], 1), a, f"{kind}: triple_affine_opt(0)")

        exp_sqrt5 = [iter_sqrt_ref(v, 5) for v in a]
        require_equal(run_verified("iter_sqrt_raw.spv", [a, zeros], [n, 5], 1), exp_sqrt5, f"{kind}: iter_sqrt_raw(5)")
        require_equal(run_verified("iter_sqrt_opt.spv", [a, zeros], [n, 5], 1), exp_sqrt5, f"{kind}: iter_sqrt_opt(5)")
        require_equal(run_verified("iter_sqrt_opt.spv", [a, zeros], [n, 0], 1), zeros, f"{kind}: iter_sqrt_opt(0)")

        exp_uload5 = [iter_u32_load_ref(v, 5) for v in a]
        require_equal(run_verified("iter_u32_load_raw.spv", [a, zeros], [n, 5], 1), exp_uload5, f"{kind}: iter_u32_load_raw(5)")
        require_equal(run_verified("iter_u32_load_opt.spv", [a, zeros], [n, 5], 1), exp_uload5, f"{kind}: iter_u32_load_opt(5)")

        exp_drcp_1 = [dual_rcp_ref(v, 4)[0] for v in a]
        exp_drcp_2 = [dual_rcp_ref(v, 4)[1] for v in a]
        out_drcp_raw = run_verified_all("dual_rcp_raw.spv", [a, zeros, zeros], [n, 4])
        out_drcp_opt = run_verified_all("dual_rcp_opt.spv", [a, zeros, zeros], [n, 4])
        require_equal(out_drcp_raw[1], exp_drcp_1, f"{kind}: dual_rcp_raw[1]")
        require_equal(out_drcp_raw[2], exp_drcp_2, f"{kind}: dual_rcp_raw[2]")
        require_equal(out_drcp_opt[1], exp_drcp_1, f"{kind}: dual_rcp_opt[1]")
        require_equal(out_drcp_opt[2], exp_drcp_2, f"{kind}: dual_rcp_opt[2]")

        exp_srle_1 = [straight_rle_ref(v)[0] for v in a]
        exp_srle_2 = [straight_rle_ref(v)[1] for v in a]
        out_srle_raw = run_verified_all("straight_rle_raw.spv", [a, zeros, zeros], [n])
        out_srle_opt = run_verified_all("straight_rle_opt.spv", [a, zeros, zeros], [n])
        require_equal(out_srle_raw[1], exp_srle_1, f"{kind}: straight_rle_raw[1]")
        require_equal(out_srle_raw[2], exp_srle_2, f"{kind}: straight_rle_raw[2]")
        require_equal(out_srle_opt[1], exp_srle_1, f"{kind}: straight_rle_opt[1]")
        require_equal(out_srle_opt[2], exp_srle_2, f"{kind}: straight_rle_opt[2]")

        exp_cadd13 = [const_add_loop_ref(v, 13) for v in a]
        require_equal(run_verified("const_add_loop_raw.spv", [a, zeros], [n, 13], 1), exp_cadd13, f"{kind}: const_add_loop_raw(13)")
        require_equal(run_verified("const_add_loop_opt.spv", [a, zeros], [n, 13], 1), exp_cadd13, f"{kind}: const_add_loop_opt(13)")

        res: dict = {
            "device": runner.device_name,
            "kind": kind,
            "verified_elements": n,
            "verified_kernels": len(KERNEL_SPECS),
            "all_kernels_exact": True,
        }

        # 2. Persistent device-resident + end-to-end paired AB/BA benchmarks (only on real GPU).
        if kind == "gpu" and bench_n > 0:
            ba, bb, bc, bd = make_inputs(bench_n)
            bz = [0] * bench_n
            check_indices = sorted(
                {i for i in range(min(64, bench_n))}
                | {bench_n // 4, bench_n // 2, (3 * bench_n) // 4, bench_n - 1}
            )

            def bench_persistent_pair(
                name_a: str, name_b: str, bufs: list[list[int]], scalars: list[int], expected_fn, out_idx: int = -1
            ) -> dict:
                wga = (bench_n + WG_X_BY_FILE[name_a] - 1) // WG_X_BY_FILE[name_a]
                wgb = (bench_n + WG_X_BY_FILE[name_b] - 1) // WG_X_BY_FILE[name_b]
                ka = PersistentKernel(vk_mod, runner, spv_dir / name_a, bufs, scalars, (wga, 1, 1))
                kb = PersistentKernel(vk_mod, runner, spv_dir / name_b, bufs, scalars, (wgb, 1, 1))
                try:
                    # Warmup GPU clocks + verify actual benchmarked configuration outside timed region.
                    for _ in range(4):
                        ka.dispatch_ns()
                        kb.dispatch_ns()
                    oi = (len(bufs) - 1) if out_idx < 0 else out_idx
                    out_a = ka.read_output(oi)
                    out_b = kb.read_output(oi)
                    require_equal(out_a, out_b, f"{name_a} vs {name_b} full output")
                    for idx in check_indices:
                        require_equal(out_a[idx], expected_fn(idx), f"{name_a}[{idx}] exact benchmark check")

                    a_ns, b_ns, deltas = [], [], []
                    for p in range(pairs):
                        if p % 2 == 0:
                            ta, tb = ka.dispatch_ns(), kb.dispatch_ns()
                        else:
                            tb, ta = kb.dispatch_ns(), ka.dispatch_ns()
                        a_ns.append(ta)
                        b_ns.append(tb)
                        deltas.append(ta - tb)
                    return summarize_deltas(a_ns, b_ns, deltas, bench_n)
                finally:
                    ka.close()
                    kb.close()
                    vk_mod.vk_check(runner.lib.vkResetDescriptorPool(runner.device, runner.desc_pool, 0), "resetDescPool")

            def bench_e2e_pair(
                name_a: str, name_b: str, bufs: list[list[int]], scalars: list[int], expected_fn,
                in_indices: tuple[int, ...] = (0,), out_idx: int = -1,
            ) -> dict:
                """Time host-to-GPU upload + compute dispatch + GPU-to-host readback on contiguous u32 buffers."""
                oi = (len(bufs) - 1) if out_idx < 0 else out_idx
                wga = (bench_n + WG_X_BY_FILE[name_a] - 1) // WG_X_BY_FILE[name_a]
                wgb = (bench_n + WG_X_BY_FILE[name_b] - 1) // WG_X_BY_FILE[name_b]
                in_packed = []
                for bi in in_indices:
                    raw = struct.pack(f"<{len(bufs[bi])}I", *(v & 0xFFFFFFFF for v in bufs[bi]))
                    arr = (ctypes.c_uint32 * len(bufs[bi])).from_buffer_copy(raw)
                    in_packed.append((bi, arr, len(raw)))
                out_count = len(bufs[oi])
                out_bytes = out_count * 4
                out_a = (ctypes.c_uint32 * out_count)()
                out_b = (ctypes.c_uint32 * out_count)()
                ka = PersistentKernel(vk_mod, runner, spv_dir / name_a, bufs, scalars, (wga, 1, 1))
                kb = PersistentKernel(vk_mod, runner, spv_dir / name_b, bufs, scalars, (wgb, 1, 1))
                try:
                    for _ in range(2):
                        ka.end_to_end_ns(in_packed, oi, out_a, out_bytes)
                        kb.end_to_end_ns(in_packed, oi, out_b, out_bytes)
                    require_equal(bytes(out_a), bytes(out_b), f"e2e {name_a} vs {name_b} full output")
                    for idx in check_indices:
                        require_equal(int(out_a[idx]), expected_fn(idx), f"e2e {name_a}[{idx}] exact check")

                    a_ns, b_ns, deltas = [], [], []
                    for p in range(pairs):
                        if p % 2 == 0:
                            ta = ka.end_to_end_ns(in_packed, oi, out_a, out_bytes)
                            tb = kb.end_to_end_ns(in_packed, oi, out_b, out_bytes)
                        else:
                            tb = kb.end_to_end_ns(in_packed, oi, out_b, out_bytes)
                            ta = ka.end_to_end_ns(in_packed, oi, out_a, out_bytes)
                        a_ns.append(ta)
                        b_ns.append(tb)
                        deltas.append(ta - tb)
                    return summarize_deltas(a_ns, b_ns, deltas, bench_n)
                finally:
                    ka.close()
                    kb.close()
                    vk_mod.vk_check(runner.lib.vkResetDescriptorPool(runner.device, runner.desc_pool, 0), "resetDescPool")

            affine_iters = max(loop_iters, 32768)
            sqrt_iters = 128
            uload_iters = 512
            drcp_iters = 64

            res["device_resident"] = {
                "sum4_left_vs_bal": bench_persistent_pair(
                    "sum4_left.spv", "sum4_bal.spv", [ba, bb, bc, bd, bz], [bench_n],
                    lambda i: (ba[i] + bb[i] + bc[i] + bd[i]) & 0xFFFFFFFF,
                ),
                "triple_adds_vs_shift": bench_persistent_pair(
                    "triple_adds.spv", "triple_shift.spv", [ba, bz], [bench_n],
                    lambda i: (ba[i] * 3) & 0xFFFFFFFF,
                ),
                f"triple_mul_vs_shift_{loop_iters}iters": bench_persistent_pair(
                    "triple_mul_loop.spv", "triple_shift_loop.spv", [ba, bz], [bench_n, loop_iters],
                    lambda i: triple_loop_ref(ba[i], loop_iters),
                ),
                f"triple_mul_vs_affine_opt_{affine_iters}iters": bench_persistent_pair(
                    "triple_mul_loop.spv", "triple_affine_opt.spv", [ba, bz], [bench_n, affine_iters],
                    lambda i: triple_loop_ref(ba[i], affine_iters),
                ),
                f"iter_sqrt_raw_vs_licm_{sqrt_iters}iters": bench_persistent_pair(
                    "iter_sqrt_raw.spv", "iter_sqrt_opt.spv", [ba, bz], [bench_n, sqrt_iters],
                    lambda i: iter_sqrt_ref(ba[i], sqrt_iters),
                ),
                f"iter_u32_load_raw_vs_licm_{uload_iters}iters": bench_persistent_pair(
                    "iter_u32_load_raw.spv", "iter_u32_load_opt.spv", [ba, bz], [bench_n, uload_iters],
                    lambda i: iter_u32_load_ref(ba[i], uload_iters),
                ),
                f"dual_rcp_raw_vs_pipeline_{drcp_iters}iters": bench_persistent_pair(
                    "dual_rcp_raw.spv", "dual_rcp_opt.spv", [ba, bz, bz], [bench_n, drcp_iters],
                    lambda i: dual_rcp_ref(ba[i], drcp_iters)[1],
                    out_idx=2,
                ),
                "straight_rle_raw_vs_opt": bench_persistent_pair(
                    "straight_rle_raw.spv", "straight_rle_opt.spv", [ba, bz, bz], [bench_n],
                    lambda i: straight_rle_ref(ba[i])[1],
                    out_idx=2,
                ),
                f"const_add_loop_raw_vs_pipeline_{affine_iters}iters": bench_persistent_pair(
                    "const_add_loop_raw.spv", "const_add_loop_opt.spv", [ba, bz], [bench_n, affine_iters],
                    lambda i: const_add_loop_ref(ba[i], affine_iters),
                ),
            }

            res["end_to_end"] = {
                f"triple_mul_vs_affine_opt_{affine_iters}iters": bench_e2e_pair(
                    "triple_mul_loop.spv", "triple_affine_opt.spv", [ba, bz], [bench_n, affine_iters],
                    lambda i: triple_loop_ref(ba[i], affine_iters),
                ),
                f"iter_sqrt_raw_vs_licm_{sqrt_iters}iters": bench_e2e_pair(
                    "iter_sqrt_raw.spv", "iter_sqrt_opt.spv", [ba, bz], [bench_n, sqrt_iters],
                    lambda i: iter_sqrt_ref(ba[i], sqrt_iters),
                ),
                f"iter_u32_load_raw_vs_licm_{uload_iters}iters": bench_e2e_pair(
                    "iter_u32_load_raw.spv", "iter_u32_load_opt.spv", [ba, bz], [bench_n, uload_iters],
                    lambda i: iter_u32_load_ref(ba[i], uload_iters),
                ),
                f"dual_rcp_raw_vs_pipeline_{drcp_iters}iters": bench_e2e_pair(
                    "dual_rcp_raw.spv", "dual_rcp_opt.spv", [ba, bz, bz], [bench_n, drcp_iters],
                    lambda i: dual_rcp_ref(ba[i], drcp_iters)[1],
                    out_idx=2,
                ),
                f"const_add_loop_raw_vs_pipeline_{affine_iters}iters": bench_e2e_pair(
                    "const_add_loop_raw.spv", "const_add_loop_opt.spv", [ba, bz], [bench_n, affine_iters],
                    lambda i: const_add_loop_ref(ba[i], affine_iters),
                ),
            }

            t0 = perf_counter_ns()
            e2e_out = run_verified("sum4_bal.spv", [ba, bb, bc, bd, bz], [bench_n], 4)
            res["end_to_end_sum4_bal_ms"] = round((perf_counter_ns() - t0) / 1e6, 3)
            for idx in check_indices:
                require_equal(e2e_out[idx], (ba[idx] + bb[idx] + bc[idx] + bd[idx]) & 0xFFFFFFFF, f"e2e sum4_bal[{idx}]")

        return res
    finally:
        runner.close()


def emit_spv_modules(out_dir: Path) -> dict[str, int]:
    entries = ",\n".join(f'  ("{k}", {expr})' for k, expr, _wg in KERNEL_SPECS)
    extract = (
        'open use "lib/surface.disp"\n'
        'open use raw "lib/raw_util.disp"\n'
        'open use raw "lib/io.disp"\n'
        'open use raw "lib/gpu/spirv.disp"\n'
        'open use raw "lib/gpu/surface.disp"\n'
        'open use raw "lib/legacy_compiler/flywheel/elf_audit.disp"\n'
        'open use "lib/wire/gpu_wire.disp"\n'
        'let eff_bind := IO.bind\n'
        'let rec emit := {ps} =>\n'
        '  if (ps.is_nil) { IO.pure(t) }\n'
        '  else {\n'
        '    let (k, b) := ps.head\n'
        '    _ <- IO.print(raw_str_concat([k, "=", image_hex(b)]))\n'
        '    emit(ps.tail)\n'
        '  }\n'
        'main := emit([\n'
        f'{entries},\n'
        '])\n'
    )
    capped_env = dict(
        os.environ,
        DISP_ROOT=str(ROOT),
        DISP_MEM_MAX=os.environ.get("DISP_MEM_MAX", "3G"),
        DISP_SWAP_MAX=os.environ.get("DISP_SWAP_MAX", "256M"),
        DISP_TIMEOUT=os.environ.get("DISP_TIMEOUT", "180"),
    )
    r = subprocess.run(
        [str(ROOT / "scripts/capped.sh"), str(DISP), "run", "-e", extract],
        cwd=ROOT,
        env=capped_env,
        text=True,
        capture_output=True,
    )
    if r.returncode != 0:
        raise RuntimeError(f"SPIR-V emit failed:\n{r.stdout}\n{r.stderr}")
    values = dict(line.split("=", 1) for line in r.stdout.splitlines() if "=" in line)
    spv_dir = out_dir / "spv"
    spv_dir.mkdir()
    vk_mod = load_vulkan_module()
    sizes = {}
    for k, _expr, _wg in KERNEL_SPECS:
        if k not in values:
            raise RuntimeError(f"missing emitted SPIR-V module {k}")
        raw_bytes = bytes.fromhex(values[k].strip())
        p = spv_dir / f"{k}.spv"
        p.write_bytes(raw_bytes)
        vk_mod.validate_spirv_file(p)
        sizes[p.name] = len(raw_bytes)
    return sizes


def run_remote_host(
    remote_cmd: list[str],
    remote_host_args: list[str],
    host: str,
    spv_dir: Path,
    bench_n: int,
    pairs: int,
    loop_iters: int,
    cpu_icd: str,
    gpu_icd: str,
    remote_dir: str = "",
    skip_cpu: bool = False,
) -> dict:
    payload = {p.name: p.read_bytes().hex() for p in sorted(spv_dir.glob("*.spv"))}
    b64_json = json.dumps(payload)
    cpu_env = f"VK_ICD_FILENAMES={shlex.quote(cpu_icd)} " if cpu_icd else ""
    gpu_env = f"VK_ICD_FILENAMES={shlex.quote(gpu_icd)} " if gpu_icd else ""
    cd_part = f"cd {shlex.quote(remote_dir)} && " if remote_dir else ""
    cpu_part = (
        ""
        if skip_cpu
        else f'{cpu_env}"$py" bench/wire/gpu.py --worker "$tmp" --kind cpu --bench-n 0 --loop-iters {loop_iters} && '
    )
    cmd = (
        f'{cd_part}tmp=$(mktemp -d /tmp/disp-gpu-XXXXXX) && trap \'rm -rf "$tmp"\' EXIT && '
        'py=$(command -v python || command -v python3) && '
        '"$py" -c \'import json, pathlib, sys; d=pathlib.Path(sys.argv[1]); '
        '[d.joinpath(k).write_bytes(bytes.fromhex(v)) for k,v in json.loads(sys.argv[2]).items()]\' '
        f'"$tmp" {shlex.quote(b64_json)} && '
        f'{cpu_part}'
        f'{gpu_env}"$py" bench/wire/gpu.py --worker "$tmp" --kind gpu --bench-n {bench_n} --pairs {pairs} --loop-iters {loop_iters}'
    )
    r = subprocess.run([*remote_cmd, host, *remote_host_args, cmd], cwd=ROOT, text=True, capture_output=True, timeout=300)
    if r.returncode != 0:
        raise RuntimeError(f"remote GPU worker failed ({r.returncode}):\n{r.stdout}\n{r.stderr}")
    objs = [json.loads(line) for line in r.stdout.splitlines() if line.strip().startswith("{")]
    expected = 1 if skip_cpu else 2
    if len(objs) < expected:
        raise RuntimeError(f"expected {expected} JSON report(s) from remote worker, got {len(objs)}")
    if skip_cpu:
        return {"gpu_vulkan": objs[0]}
    return {"cpu_vulkan": objs[0], "gpu_vulkan": objs[1]}


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--worker", type=Path, help=argparse.SUPPRESS)
    ap.add_argument("--kind", choices=("cpu", "gpu"), default="gpu")
    ap.add_argument("--hosts", default="", help="Comma-separated remote hosts (omit to run locally)")
    ap.add_argument("--remote-cmd", default="ssh", help="Remote runner command prefix (e.g. 'ssh' or site wrapper)")
    ap.add_argument("--remote-host-args", default="", help="Extra arguments passed after <host> (e.g. '--no-sync --')")
    ap.add_argument("--remote-dir", default="", help="Remote repo checkout directory to cd into before running")
    ap.add_argument("--skip-cpu", action="store_true", help="Run only the GPU Vulkan pass on remote hosts")
    ap.add_argument("--cpu-icd", default="/usr/share/vulkan/icd.d/lvp_icd.json", help="Vulkan ICD JSON for CPU worker")
    ap.add_argument("--gpu-icd", default="", help="Vulkan ICD JSON for GPU worker (optional)")
    ap.add_argument("--bench-n", type=int, default=65536)
    ap.add_argument("--pairs", type=int, default=16)
    ap.add_argument("--loop-iters", type=int, default=4096)
    args = ap.parse_args()

    if args.bench_n < 0 or args.pairs <= 0 or args.loop_iters <= 0:
        raise SystemExit("--bench-n must be >= 0, --pairs and --loop-iters must be > 0")

    if args.worker is not None:
        print(json.dumps(verify_and_bench_worker(args.worker, args.kind, args.bench_n, args.pairs, args.loop_iters)))
        return

    with tempfile.TemporaryDirectory(prefix="disp-wire-spv-") as tmp:
        tmp_path = Path(tmp)
        spv_sizes = emit_spv_modules(tmp_path)
        spv_dir = tmp_path / "spv"
        hosts = [h.strip() for h in args.hosts.split(",") if h.strip()]
        if not hosts:
            local_res = verify_and_bench_worker(spv_dir, args.kind, args.bench_n, args.pairs, args.loop_iters)
            print(json.dumps({"spirv_validated_bytes": spv_sizes, "local": local_res}, indent=2))
            return
        remote_cmd = shlex.split(args.remote_cmd)
        remote_host_args = shlex.split(args.remote_host_args) if args.remote_host_args else []
        results = {}
        with ThreadPoolExecutor(max_workers=len(hosts)) as pool:
            futs = {
                f"worker_{idx + 1}": pool.submit(
                    run_remote_host, remote_cmd, remote_host_args, host, spv_dir, args.bench_n, args.pairs,
                    args.loop_iters, args.cpu_icd, args.gpu_icd, args.remote_dir, args.skip_cpu,
                )
                for idx, host in enumerate(hosts)
            }
            for label, fut in futs.items():
                results[label] = fut.result()
        print(json.dumps({"spirv_validated_bytes": spv_sizes, "workers": results}, indent=2))


if __name__ == "__main__":
    main()
