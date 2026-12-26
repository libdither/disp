#!/usr/bin/env python
"""Emit SPIR-V 1.3 shaders from `lib/wire/gpu_wire.disp`, validate them, and verify +
benchmark them on Vulkan CPU and GPU targets (locally or across configurable remote hosts).

Separates end-to-end invocation latency (buffer alloc + pipeline build + dispatch + readback)
from persistent device-resident compute latency (reused buffers, pipeline, descriptor set,
and pre-recorded command buffer with fence reset).
"""

import argparse
from concurrent.futures import ThreadPoolExecutor
import ctypes
import importlib.util
import json
import os
from pathlib import Path
import shlex
from statistics import median, quantiles
import subprocess
import tempfile
from time import perf_counter_ns

ROOT = Path(__file__).resolve().parents[2]
DISP = Path(os.environ.get("DISP_NATIVE") or ROOT / ".disp-cache/native/disp")

VK_PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU = 1
VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU = 2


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
    edges = [0, 1, 2, 7, 42, 0x55555555, 0xAAAAAAAA, 0x7FFFFFFF, 0x80000000, 0xFFFFFFFE, 0xFFFFFFFF]
    a, b, c, d = [0] * n, [0] * n, [0] * n, [0] * n
    s = 0x9E3779B97F4A7C15
    for i in range(n):
        if i < len(edges):
            v = edges[i]
            a[i], b[i], c[i], d[i] = v, edges[(i * 3 + 1) % len(edges)], edges[(i * 5 + 2) % len(edges)], edges[(i * 7 + 3) % len(edges)]
        else:
            s = (s * 6364136223846793005 + 1442695040888963407) & 0xFFFFFFFFFFFFFFFF
            a[i], b[i] = (s >> 32) & 0xFFFFFFFF, s & 0xFFFFFFFF
            s = (s * 6364136223846793005 + 1442695040888963407) & 0xFFFFFFFFFFFFFFFF
            c[i], d[i] = (s >> 32) & 0xFFFFFFFF, s & 0xFFFFFFFF
    return a, b, c, d


def triple_loop_ref(v: int, iters: int) -> int:
    x = v & 0xFFFFFFFF
    for _ in range(iters):
        x = (x * 3 + 1) & 0xFFFFFFFF
    return x


def summarize_deltas(a_ns: list[int], b_ns: list[int], deltas: list[int], elements: int) -> dict:
    q1, q2, q3 = quantiles(deltas, n=4) if len(deltas) >= 4 else (min(deltas), median(deltas), max(deltas))
    return {
        "elements": elements,
        "pairs": len(deltas),
        "b_wins": sum(1 for d in deltas if d > 0),
        "a_median_ms": round(median(a_ns) / 1e6, 4),
        "b_median_ms": round(median(b_ns) / 1e6, 4),
        "median_delta_ms": round(median(deltas) / 1e6, 4),
        "quartiles_delta_ms": [round(q1 / 1e6, 4), round(q2 / 1e6, 4), round(q3 / 1e6, 4)],
        "raw_deltas_ns": deltas,
    }


def verify_and_bench_worker(spv_dir: Path, kind: str, bench_n: int, pairs: int, loop_iters: int) -> dict:
    vk_mod = load_vulkan_module()
    runner = make_gpu_runner(vk_mod, kind)
    try:
        # 1. Exact bit-for-bit verification on 1024 edge + pseudorandom inputs.
        n = 1024
        a, b, c, d = make_inputs(n)
        zeros = [0] * n

        def run_verified(name: str, bufs: list[list[int]], scalars: list[int], out_idx: int) -> list[int]:
            elem_count = len(bufs[0])
            groups = (elem_count + 63) // 64
            res = runner.run_stages(
                [{"spv_path": spv_dir / name, "bindings": list(range(len(bufs))), "scalars": scalars, "dispatch": (groups, 1, 1)}],
                bufs,
            )[out_idx]
            vk_mod.vk_check(runner.lib.vkResetDescriptorPool(runner.device, runner.desc_pool, 0), "resetDescPool")
            return res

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

        res: dict = {
            "device": runner.device_name,
            "kind": kind,
            "verified_elements": n,
            "all_7_kernels_exact": True,
        }

        # 2. Persistent device-resident paired AB/BA benchmark (only on real GPU).
        if kind == "gpu" and bench_n > 0:
            ba, bb, bc, bd = make_inputs(bench_n)
            bz = [0] * bench_n
            bwg = (bench_n + 63) // 64
            # Always check the first 64 indices (clamped to bench_n) plus mid/tail points independently.
            check_indices = sorted(
                {i for i in range(min(64, bench_n))}
                | {bench_n // 4, bench_n // 2, (3 * bench_n) // 4, bench_n - 1}
            )

            def bench_persistent_pair(name_a: str, name_b: str, bufs: list[list[int]], scalars: list[int], expected_fn) -> dict:
                ka = PersistentKernel(vk_mod, runner, spv_dir / name_a, bufs, scalars, (bwg, 1, 1))
                kb = PersistentKernel(vk_mod, runner, spv_dir / name_b, bufs, scalars, (bwg, 1, 1))
                try:
                    # Warmup GPU clocks + verify actual benchmarked configuration outside timed region.
                    for _ in range(4):
                        ka.dispatch_ns()
                        kb.dispatch_ns()
                    out_idx = len(bufs) - 1
                    out_a = ka.read_output(out_idx)
                    out_b = kb.read_output(out_idx)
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
            }
            # Also report one full end-to-end (alloc + compile + full dispatch + readback) invocation and verify it.
            t0 = perf_counter_ns()
            e2e_out = run_verified("sum4_bal.spv", [ba, bb, bc, bd, bz], [bench_n], 4)
            res["end_to_end_sum4_bal_ms"] = round((perf_counter_ns() - t0) / 1e6, 3)
            for idx in check_indices:
                require_equal(e2e_out[idx], (ba[idx] + bb[idx] + bc[idx] + bd[idx]) & 0xFFFFFFFF, f"e2e sum4_bal[{idx}]")

        return res
    finally:
        runner.close()


def emit_spv_modules(out_dir: Path) -> dict[str, int]:
    keys = (
        "sum4_left", "sum4_bal", "avg_carryless",
        "triple_shift", "triple_adds",
        "triple_mul_loop", "triple_shift_loop",
    )
    extract = (
        'open use "lib/surface.disp"\n'
        'open use raw "lib/raw_util.disp"\n'
        'open use raw "lib/io.disp"\n'
        'open use raw "lib/gpu/surface.disp"\n'
        'open use raw "lib/flywheel/elf_audit.disp"\n'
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
        '  ("sum4_left", g_compile_spirv(gpu_kernel_sum4_left)),\n'
        '  ("sum4_bal", g_compile_spirv(gpu_kernel_sum4_bal)),\n'
        '  ("avg_carryless", g_compile_spirv(gpu_kernel_avg_carryless)),\n'
        '  ("triple_shift", g_compile_spirv(gpu_kernel_triple_shift)),\n'
        '  ("triple_adds", g_compile_spirv(gpu_kernel_triple_adds)),\n'
        '  ("triple_mul_loop", g_compile_spirv(gpu_kernel_triple_mul_loop)),\n'
        '  ("triple_shift_loop", g_compile_spirv(gpu_kernel_triple_shift_loop)),\n'
        '])\n'
    )
    capped_env = dict(
        os.environ,
        DISP_ROOT=str(ROOT),
        DISP_MEM_MAX=os.environ.get("DISP_MEM_MAX", "3G"),
        DISP_SWAP_MAX=os.environ.get("DISP_SWAP_MAX", "0"),
        DISP_TIMEOUT=os.environ.get("DISP_TIMEOUT", "120"),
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
    for k in keys:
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
    r = subprocess.run([*remote_cmd, host, *remote_host_args, cmd], cwd=ROOT, text=True, capture_output=True, timeout=240)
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
