#!/usr/bin/env python
"""Validate Disp-emitted SPIR-V 1.3 shaders and execute them on Vulkan (Lavapipe CPU first, then GPU)."""
import argparse
import ctypes
from fractions import Fraction
import glob
import json
import math
import os
from pathlib import Path
import shutil
import struct
import subprocess
import sys
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]

# ---- Vulkan 1.1 ctypes bindings (64-bit Linux ABI, zero external dependencies)

VK_SUCCESS = 0
VK_STRUCTURE_TYPE_APPLICATION_INFO = 0
VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO = 1
VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO = 2
VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO = 3
VK_STRUCTURE_TYPE_SUBMIT_INFO = 4
VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO = 5
VK_STRUCTURE_TYPE_FENCE_CREATE_INFO = 8
VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO = 12
VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO = 16
VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO = 18
VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO = 29
VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO = 30
VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO = 32
VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO = 33
VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO = 34
VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET = 35
VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO = 39
VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO = 40
VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO = 42
VK_STRUCTURE_TYPE_MEMORY_BARRIER = 46

VK_PIPELINE_BIND_POINT_COMPUTE = 1
VK_DESCRIPTOR_TYPE_STORAGE_BUFFER = 7
VK_SHADER_STAGE_COMPUTE_BIT = 0x20
VK_BUFFER_USAGE_STORAGE_BUFFER_BIT = 0x20
VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT = 0x02
VK_MEMORY_PROPERTY_HOST_COHERENT_BIT = 0x04
VK_ACCESS_SHADER_READ_BIT = 0x20
VK_ACCESS_SHADER_WRITE_BIT = 0x40
VK_ACCESS_HOST_READ_BIT = 0x2000
VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT = 0x800
VK_PIPELINE_STAGE_HOST_BIT = 0x4000
VK_QUEUE_COMPUTE_BIT = 0x02
VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU = 2
VK_PHYSICAL_DEVICE_TYPE_CPU = 4
VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT = 0x01
VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT = 0x02
VK_ERROR_INITIALIZATION_FAILED = -3
VK_ERROR_INCOMPATIBLE_DRIVER = -9
VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2 = 1000059001
VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DRIVER_PROPERTIES = 1000196000
VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FLOAT_CONTROLS_PROPERTIES = 1000197000
VK_DRIVER_ID_MESA_RADV = 3
VK_DRIVER_ID_MESA_LLVMPIPE = 13
VK_WHOLE_SIZE = 0xFFFFFFFFFFFFFFFF
VK_API_VERSION_1_1 = (1 << 22) | (1 << 12)
VK_API_VERSION_1_2 = (1 << 22) | (2 << 12)


class VulkanDeviceUnavailableError(LookupError):
    """Raised during discovery when a target ICD/hardware device is unavailable."""


def require(cond: bool, msg: str) -> None:
    """Runtime check enforced even under `python -O`."""
    if not cond:
        raise AssertionError(msg)


class VkApplicationInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("pApplicationName", ctypes.c_char_p),
        ("applicationVersion", ctypes.c_uint32),
        ("pEngineName", ctypes.c_char_p),
        ("engineVersion", ctypes.c_uint32),
        ("apiVersion", ctypes.c_uint32),
    ]


class VkInstanceCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("pApplicationInfo", ctypes.POINTER(VkApplicationInfo)),
        ("enabledLayerCount", ctypes.c_uint32),
        ("ppEnabledLayerNames", ctypes.c_void_p),
        ("enabledExtensionCount", ctypes.c_uint32),
        ("ppEnabledExtensionNames", ctypes.c_void_p),
    ]


class VkPhysicalDevicePropertiesBuf(ctypes.Structure):
    _fields_ = [
        ("apiVersion", ctypes.c_uint32),
        ("driverVersion", ctypes.c_uint32),
        ("vendorID", ctypes.c_uint32),
        ("deviceID", ctypes.c_uint32),
        ("deviceType", ctypes.c_uint32),
        ("deviceName", ctypes.c_char * 256),
        ("pipelineCacheUUID", ctypes.c_uint8 * 16),
        ("_rest", ctypes.c_uint64 * 256),
    ]


class VkPhysicalDeviceFloatControlsProperties(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("denormBehaviorIndependence", ctypes.c_uint32),
        ("roundingModeIndependence", ctypes.c_uint32),
        ("shaderSignedZeroInfNanPreserveFloat16", ctypes.c_uint32),
        ("shaderSignedZeroInfNanPreserveFloat32", ctypes.c_uint32),
        ("shaderSignedZeroInfNanPreserveFloat64", ctypes.c_uint32),
        ("shaderDenormPreserveFloat16", ctypes.c_uint32),
        ("shaderDenormPreserveFloat32", ctypes.c_uint32),
        ("shaderDenormPreserveFloat64", ctypes.c_uint32),
        ("shaderDenormFlushToZeroFloat16", ctypes.c_uint32),
        ("shaderDenormFlushToZeroFloat32", ctypes.c_uint32),
        ("shaderDenormFlushToZeroFloat64", ctypes.c_uint32),
        ("shaderRoundingModeRTEFloat16", ctypes.c_uint32),
        ("shaderRoundingModeRTEFloat32", ctypes.c_uint32),
        ("shaderRoundingModeRTEFloat64", ctypes.c_uint32),
        ("shaderRoundingModeRTZFloat16", ctypes.c_uint32),
        ("shaderRoundingModeRTZFloat32", ctypes.c_uint32),
        ("shaderRoundingModeRTZFloat64", ctypes.c_uint32),
    ]


class VkPhysicalDeviceDriverProperties(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("driverID", ctypes.c_uint32),
        ("driverName", ctypes.c_char * 256),
        ("driverInfo", ctypes.c_char * 256),
        ("conformanceVersion", ctypes.c_uint8 * 4),
    ]


class VkPhysicalDeviceProperties2(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("properties", VkPhysicalDevicePropertiesBuf),
    ]


class VkExtensionProperties(ctypes.Structure):
    _fields_ = [
        ("extensionName", ctypes.c_char * 256),
        ("specVersion", ctypes.c_uint32),
    ]


class VkMemoryType(ctypes.Structure):
    _fields_ = [("propertyFlags", ctypes.c_uint32), ("heapIndex", ctypes.c_uint32)]


class VkPhysicalDeviceMemoryPropertiesBuf(ctypes.Structure):
    _fields_ = [
        ("memoryTypeCount", ctypes.c_uint32),
        ("memoryTypes", VkMemoryType * 32),
        ("memoryHeapCount", ctypes.c_uint32),
        ("_heap_pad", ctypes.c_uint32),
        ("_rest", ctypes.c_uint64 * 64),
    ]


class VkQueueFamilyProperties(ctypes.Structure):
    _fields_ = [
        ("queueFlags", ctypes.c_uint32),
        ("queueCount", ctypes.c_uint32),
        ("timestampValidBits", ctypes.c_uint32),
        ("minImageTransferGranularity", ctypes.c_uint32 * 3),
    ]


class VkDeviceQueueCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("queueFamilyIndex", ctypes.c_uint32),
        ("queueCount", ctypes.c_uint32),
        ("pQueuePriorities", ctypes.POINTER(ctypes.c_float)),
    ]


class VkDeviceCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("queueCreateInfoCount", ctypes.c_uint32),
        ("pQueueCreateInfos", ctypes.POINTER(VkDeviceQueueCreateInfo)),
        ("enabledLayerCount", ctypes.c_uint32),
        ("ppEnabledLayerNames", ctypes.c_void_p),
        ("enabledExtensionCount", ctypes.c_uint32),
        ("ppEnabledExtensionNames", ctypes.c_void_p),
        ("pEnabledFeatures", ctypes.c_void_p),
    ]


class VkBufferCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("size", ctypes.c_uint64),
        ("usage", ctypes.c_uint32),
        ("sharingMode", ctypes.c_uint32),
        ("queueFamilyIndexCount", ctypes.c_uint32),
        ("pQueueFamilyIndices", ctypes.c_void_p),
    ]


class VkMemoryRequirements(ctypes.Structure):
    _fields_ = [
        ("size", ctypes.c_uint64),
        ("alignment", ctypes.c_uint64),
        ("memoryTypeBits", ctypes.c_uint32),
    ]


class VkMemoryAllocateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("allocationSize", ctypes.c_uint64),
        ("memoryTypeIndex", ctypes.c_uint32),
    ]


class VkDescriptorSetLayoutBinding(ctypes.Structure):
    _fields_ = [
        ("binding", ctypes.c_uint32),
        ("descriptorType", ctypes.c_uint32),
        ("descriptorCount", ctypes.c_uint32),
        ("stageFlags", ctypes.c_uint32),
        ("pImmutableSamplers", ctypes.c_void_p),
    ]


class VkDescriptorSetLayoutCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("bindingCount", ctypes.c_uint32),
        ("pBindings", ctypes.POINTER(VkDescriptorSetLayoutBinding)),
    ]


class VkPushConstantRange(ctypes.Structure):
    _fields_ = [
        ("stageFlags", ctypes.c_uint32),
        ("offset", ctypes.c_uint32),
        ("size", ctypes.c_uint32),
    ]


class VkPipelineLayoutCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("setLayoutCount", ctypes.c_uint32),
        ("pSetLayouts", ctypes.POINTER(ctypes.c_uint64)),
        ("pushConstantRangeCount", ctypes.c_uint32),
        ("pPushConstantRanges", ctypes.POINTER(VkPushConstantRange)),
    ]


class VkShaderModuleCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("codeSize", ctypes.c_size_t),
        ("pCode", ctypes.POINTER(ctypes.c_uint32)),
    ]


class VkPipelineShaderStageCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("stage", ctypes.c_uint32),
        ("module", ctypes.c_uint64),
        ("pName", ctypes.c_char_p),
        ("pSpecializationInfo", ctypes.c_void_p),
    ]


class VkComputePipelineCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("stage", VkPipelineShaderStageCreateInfo),
        ("layout", ctypes.c_uint64),
        ("basePipelineHandle", ctypes.c_uint64),
        ("basePipelineIndex", ctypes.c_int32),
    ]


class VkDescriptorPoolSize(ctypes.Structure):
    _fields_ = [("type", ctypes.c_uint32), ("descriptorCount", ctypes.c_uint32)]


class VkDescriptorPoolCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("maxSets", ctypes.c_uint32),
        ("poolSizeCount", ctypes.c_uint32),
        ("pPoolSizes", ctypes.POINTER(VkDescriptorPoolSize)),
    ]


class VkDescriptorSetAllocateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("descriptorPool", ctypes.c_uint64),
        ("descriptorSetCount", ctypes.c_uint32),
        ("pSetLayouts", ctypes.POINTER(ctypes.c_uint64)),
    ]


class VkDescriptorBufferInfo(ctypes.Structure):
    _fields_ = [("buffer", ctypes.c_uint64), ("offset", ctypes.c_uint64), ("range", ctypes.c_uint64)]


class VkWriteDescriptorSet(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("dstSet", ctypes.c_uint64),
        ("dstBinding", ctypes.c_uint32),
        ("dstArrayElement", ctypes.c_uint32),
        ("descriptorCount", ctypes.c_uint32),
        ("descriptorType", ctypes.c_uint32),
        ("pImageInfo", ctypes.c_void_p),
        ("pBufferInfo", ctypes.POINTER(VkDescriptorBufferInfo)),
        ("pTexelBufferView", ctypes.c_void_p),
    ]


class VkCommandPoolCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("queueFamilyIndex", ctypes.c_uint32),
    ]


class VkCommandBufferAllocateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("commandPool", ctypes.c_uint64),
        ("level", ctypes.c_uint32),
        ("commandBufferCount", ctypes.c_uint32),
    ]


class VkCommandBufferBeginInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
        ("pInheritanceInfo", ctypes.c_void_p),
    ]


class VkMemoryBarrier(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("srcAccessMask", ctypes.c_uint32),
        ("dstAccessMask", ctypes.c_uint32),
    ]


class VkSubmitInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("waitSemaphoreCount", ctypes.c_uint32),
        ("pWaitSemaphores", ctypes.c_void_p),
        ("pWaitDstStageMask", ctypes.c_void_p),
        ("commandBufferCount", ctypes.c_uint32),
        ("pCommandBuffers", ctypes.POINTER(ctypes.c_void_p)),
        ("signalSemaphoreCount", ctypes.c_uint32),
        ("pSignalSemaphores", ctypes.c_void_p),
    ]


class VkFenceCreateInfo(ctypes.Structure):
    _fields_ = [
        ("sType", ctypes.c_uint32),
        ("pNext", ctypes.c_void_p),
        ("flags", ctypes.c_uint32),
    ]


# ---- SPIR-V 1.3 strict Python structural validator

def _decode_spv_str(ops: tuple[int, ...], label: str) -> tuple[tuple[int, ...], str]:
    if not ops:
        raise AssertionError(f"{label}: empty SPIR-V literal string")
    buf = bytearray()
    for idx, w in enumerate(ops):
        bs = (w & 0xFF, (w >> 8) & 0xFF, (w >> 16) & 0xFF, (w >> 24) & 0xFF)
        for bi, bv in enumerate(bs):
            if bv == 0:
                if any(b != 0 for b in bs[bi + 1 :]):
                    raise AssertionError(f"{label}: non-zero trailing byte after NUL in string word")
                return ops[idx + 1 :], buf.decode("utf-8", errors="replace")
            buf.append(bv)
    raise AssertionError(f"{label}: unterminated SPIR-V literal string")


def validate_spirv_words(words: tuple[int, ...] | list[int], name: str = "<spv>") -> None:
    """Strict SPIR-V 1.3 validator for our single-pass, reachable-CFG, scalar-ALU, Vulkan 1.1 Relaxed Block Layout compute subset."""
    if len(words) < 5:
        raise AssertionError(f"{name}: bad SPIR-V word length {len(words)}")
    magic, version, _gen, bound, schema = words[:5]
    if magic != 0x07230203:
        raise AssertionError(f"{name}: bad SPIR-V magic 0x{magic:08x}")
    if version != 0x00010300:
        raise AssertionError(f"{name}: expected SPIR-V 1.3 (0x00010300), got 0x{version:08x}")
    if bound == 0 or bound > 0x3FFFFF or schema != 0:
        raise AssertionError(f"{name}: invalid bound={bound} schema={schema}")

    OP_EXTENSION, OP_EXT_IMPORT, OP_EXT_INST = 10, 11, 12
    OP_MEM_MODEL, OP_ENTRY_POINT, OP_EXEC_MODE, OP_CAPABILITY = 14, 15, 16, 17
    OP_TYPE_VOID, OP_TYPE_BOOL, OP_TYPE_INT, OP_TYPE_FLOAT = 19, 20, 21, 22
    OP_TYPE_VEC, OP_TYPE_ARRAY, OP_TYPE_RTARR, OP_TYPE_STRUCT = 23, 28, 29, 30
    OP_TYPE_PTR, OP_TYPE_FN, OP_CONSTANT = 32, 33, 43
    OP_FUNCTION, OP_FN_PARAM, OP_FN_END, OP_FN_CALL, OP_VARIABLE = 54, 55, 56, 57, 59
    OP_LOAD, OP_STORE, OP_ACCESS_CHAIN, OP_DECORATE, OP_MEM_DECORATE = 61, 62, 65, 71, 72
    OP_CVT_F2U, OP_CVT_F2S, OP_CVT_S2F, OP_CVT_U2F, OP_BITCAST = 109, 110, 111, 112, 124
    OP_IADD, OP_FADD, OP_ISUB, OP_FSUB, OP_IMUL, OP_FMUL, OP_FDIV = 128, 129, 130, 131, 132, 133, 136
    OP_LOG_OR, OP_LOG_AND, OP_SELECT = 166, 167, 169
    OP_CTRL_BARRIER, OP_ATOMIC_IADD = 224, 234
    OP_LOOP_MERGE, OP_SEL_MERGE = 246, 247
    OP_LABEL, OP_BRANCH, OP_BR_COND, OP_RETURN, OP_RETURN_VAL = 248, 249, 250, 253, 254

    INT_BIN_OPS = {OP_IADD, OP_ISUB, OP_IMUL} | set(range(194, 200))
    FLT_BIN_OPS = {OP_FADD, OP_FSUB, OP_FMUL, OP_FDIV}
    INT_CMP_OPS = set(range(170, 180))
    FLT_CMP_OPS = {180, 184, 186, 188, 190}
    GLOBAL_SCS = {1, 4, 9, 12}
    WRITABLE_SCS = {4, 7, 12}
    ATOMIC_SCS = {4, 12}
    EXEC_SCOPES = {2, 3}
    MEM_SCOPES = {1, 2, 3, 4}
    SEM_ORD = 0x000E
    SEM_CLS = 0x0940
    SEM_ALLOWED = 0x094E
    BUILTINS = {26, 27, 28}

    SCALAR_NUM_TAGS = {"u32", "i32", "f32"}
    INT_TAGS = {"u32", "i32"}
    SCALAR_TAGS = {"bool"} | SCALAR_NUM_TAGS

    def ty_id(ty: tuple) -> int:
        return ty[0]

    def ty_shape(ty: tuple) -> tuple:
        return ty[1]

    def ty_tag(ty: tuple) -> str:
        return ty[1][0]

    def is_scalar_num_ty(ty: tuple) -> bool:
        return ty_tag(ty) in SCALAR_NUM_TAGS

    def is_int_ty(ty: tuple) -> bool:
        return ty_tag(ty) in INT_TAGS

    def is_scalar_ty(ty: tuple) -> bool:
        return ty_tag(ty) in SCALAR_TAGS

    def is_data_ty(ty: tuple) -> bool:
        tg = ty_tag(ty)
        return tg in SCALAR_TAGS or tg in {"vec", "arr"} or (tg == "struct" and bool(ty_shape(ty)[1][1]))

    def is_ptr_pointee_ty(ty: tuple) -> bool:
        return is_data_ty(ty) or ty_tag(ty) in {"struct", "rtarr"}

    def ty_has_bool(ty: tuple) -> bool:
        tg = ty_tag(ty)
        if tg == "bool":
            return True
        if tg in {"vec", "arr"}:
            return ty_has_bool(ty_shape(ty)[1][0])
        if tg == "rtarr":
            return ty_has_bool(ty_shape(ty)[1])
        if tg == "struct":
            return any(ty_has_bool(m) for m in ty_shape(ty)[1][0])
        return False

    def elem_min_stride(ety: tuple) -> int:
        return ty_shape(ety)[1][1] * 4 if ty_tag(ety) == "vec" else 4

    def is_nonneg_int_const(cty: tuple, val: int) -> bool:
        return val < 0x80000000 if ty_tag(cty) == "i32" else True

    def is_valid_mem_scope_and_sem(scope: int, sem: int) -> bool:
        if scope not in MEM_SCOPES or (sem & ~SEM_ALLOWED) != 0:
            return False
        ord_b = sem & SEM_ORD
        cls_b = sem & SEM_CLS
        if ord_b not in {0, 2, 4, 8}:
            return False
        if sem == 0:
            return True
        return ord_b != 0 and cls_b != 0 and scope != 4 and ((sem & 256) == 0 or scope <= 2)

    defs: dict[int, tuple[str, object]] = {}
    seen_nonagg_shapes: set[tuple] = set()
    fn_refs: list[tuple[int, int]] = []
    entry_ifaces: set[int] = set()
    used_in_vars: list[tuple[int, int]] = []
    used_pc_vars: set[int] = set()
    decs: list[tuple[int, int, int, int]] = []
    seen_dec_keys: set[tuple[int, int]] = set()
    seen_builtins: set[int] = set()
    mdecs: list[tuple[int, int, int, int]] = []
    seen_mdec_keys: set[tuple[int, int]] = set()

    sec = 0
    in_fn = exp_lbl = bterm = in_entry = has_merge = False
    exp_term = 0
    cur_fn = 0
    cur_rty: tuple | None = None
    rem_params: list[tuple] = []
    cur_lbl = entry_lbl = 0
    fn_lbls: set[int] = set()
    fn_lbl_order: list[int] = []
    fn_lbl_refs: list[tuple[int, int]] = []
    blocks: dict[int, list[int]] = {}
    merges: list[tuple[bool, int, int, int, int]] = []
    used_merges: set[int] = set()
    used_conts: set[int] = set()
    val_uses: set[tuple[int, int, int]] = set()
    unmerged_brcs: list[tuple[int, int, int, int]] = []
    has_shader = has_mem = has_localsize = has_fn = False
    entry_fn = 0
    has_denorm = has_fc_ext = has_denorm_mode = False
    n_gvars = 0
    n_lvars = 0

    def chk_bound(val: int, label: str, pos: int) -> None:
        if not (0 < val < bound):
            raise AssertionError(f"{name}@{pos}: {label} id {val} out of bound [1, {bound})")

    def def_id(val: int, kind: str, info: object, pos: int) -> None:
        chk_bound(val, kind, pos)
        if val in defs:
            raise AssertionError(f"{name}@{pos}: duplicate result id {val}")
        defs[val] = (kind, info)

    def def_nonagg_type(val: int, shape: tuple, pos: int) -> None:
        require(shape not in seen_nonagg_shapes, f"{name}@{pos}: duplicate non-aggregate type {shape}")
        def_id(val, "type", (val, shape), pos)
        seen_nonagg_shapes.add(shape)

    def get_type(val: int, label: str, pos: int) -> tuple:
        chk_bound(val, label, pos)
        ent = defs.get(val)
        if ent is None or ent[0] != "type":
            raise AssertionError(f"{name}@{pos}: {label} id {val} is not a type ({ent})")
        return ent[1]  # type: ignore[return-value]

    def get_const(val: int, label: str, pos: int) -> tuple[tuple, int]:
        chk_bound(val, label, pos)
        ent = defs.get(val)
        if ent is None or ent[0] != "const":
            raise AssertionError(f"{name}@{pos}: {label} id {val} is not a constant ({ent})")
        return ent[1]  # type: ignore[return-value]

    def get_val_ty(val: int, pos: int) -> tuple:
        chk_bound(val, "val_op", pos)
        ent = defs.get(val)
        if ent is None:
            raise AssertionError(f"{name}@{pos}: undefined value id {val}")
        kind, info = ent
        if kind == "const":
            return info[0]  # type: ignore[index]
        if kind == "param":
            fn_id, ty = info  # type: ignore[misc]
            require(fn_id == cur_fn, f"{name}@{pos}: cross-function parameter reference {val}")
            return ty
        if kind == "val":
            fn_id, (ty, def_blk) = info  # type: ignore[misc]
            require(fn_id == cur_fn, f"{name}@{pos}: cross-function SSA reference {val}")
            if def_blk != cur_lbl:
                val_uses.add((cur_lbl, def_blk, pos))
            return ty
        raise AssertionError(f"{name}@{pos}: id {val} ({kind}) is not a constant or value")

    def get_ptr_info(val: int, pos: int) -> tuple[int, tuple]:
        chk_bound(val, "ptr_op", pos)
        ent = defs.get(val)
        if ent is None:
            raise AssertionError(f"{name}@{pos}: undefined pointer id {val}")
        kind, info = ent
        if kind == "var":
            ty = info  # type: ignore[assignment]
            if isinstance(ty, tuple) and ty_tag(ty) == "ptr":
                psc = ty_shape(ty)[1][0]
                if psc == 1:
                    used_in_vars.append((val, pos))
                elif psc == 9:
                    used_pc_vars.add(val)
        elif kind == "lvar":
            fn_id, ty = info  # type: ignore[misc]
            require(fn_id == cur_fn, f"{name}@{pos}: cross-function variable reference {val}")
        elif kind == "val":
            fn_id, (ty, def_blk) = info  # type: ignore[misc]
            require(fn_id == cur_fn, f"{name}@{pos}: cross-function pointer SSA reference {val}")
            if def_blk != cur_lbl:
                val_uses.add((cur_lbl, def_blk, pos))
        else:
            raise AssertionError(f"{name}@{pos}: id {val} ({kind}) is not a pointer")
        require(isinstance(ty, tuple) and ty_tag(ty) == "ptr", f"{name}@{pos}: id {val} has non-pointer type {ty}")
        return ty_shape(ty)[1]  # type: ignore[return-value]

    def reach_from_set(start: int, stops: set[int], adj: dict[int, list[int]] | None = None) -> set[int]:
        if start in stops:
            return set()
        graph = blocks if adj is None else adj
        vis = {start}
        stack = [start]
        while stack:
            u = stack.pop()
            for nxt in graph.get(u, ()):
                if nxt not in stops and nxt not in vis:
                    vis.add(nxt)
                    stack.append(nxt)
        return vis

    def reach_from(start: int, blocked: int, adj: dict[int, list[int]] | None = None) -> set[int]:
        return reach_from_set(start, set() if blocked == 0 else {blocked}, adj)

    def is_strict_dom(reachable: set[int], dom_blk: int, tgt_blk: int) -> bool:
        if dom_blk == tgt_blk:
            return False
        if tgt_blk not in reachable:
            return True
        if dom_blk == entry_lbl:
            return True
        return tgt_blk not in reach_from(entry_lbl, dom_blk)

    def innermost_loop(reachable: set[int], blk: int) -> tuple[int, int, int] | None:
        enc = [
            (hdr, merge, cont)
            for is_loop, hdr, merge, cont, _pos in merges
            if is_loop and hdr != blk and is_strict_dom(reachable, hdr, blk) and blk in reach_from(hdr, merge)
        ]
        for lh1, lm1, lc1 in enc:
            if all(lh2 == lh1 or not is_strict_dom(reachable, lh1, lh2) for lh2, _lm2, _lc2 in enc):
                return lh1, lm1, lc1
        return None

    def check_fn_cfg() -> None:
        require(entry_lbl > 0, f"{name}: function missing entry block")
        for ref, pos in fn_lbl_refs:
            require(ref != entry_lbl and ref in fn_lbls, f"{name}@{pos}: invalid branch/merge label {ref}")
        require(used_merges.isdisjoint(used_conts), f"{name}: selection/loop merge collides with continue target")
        reachable = reach_from(entry_lbl, 0)
        for lbl in fn_lbl_order:
            require(lbl in reachable, f"{name}: unreachable block {lbl}")
        require(bool(fn_lbl_order) and fn_lbl_order[0] == entry_lbl, f"{name}: entry block is not first")
        for idx_a, a in enumerate(fn_lbl_order[1:], 1):
            wo_a = reach_from(entry_lbl, a)
            for b in fn_lbl_order[:idx_a]:
                require(b in wo_a, f"{name}: dominator {a} appears after dominated block {b}")
        loop_hdrs: set[int] = set()
        for is_loop, hdr, merge, cont, pos in merges:
            if hdr not in reachable:
                continue
            il = None if is_loop else innermost_loop(reachable, hdr)
            stop_set = {merge, il[1], il[2]} if il is not None else {merge}
            require(is_strict_dom(reachable, hdr, merge), f"{name}@{pos}: merge header {hdr} does not strictly dominate merge {merge}")
            for s in blocks.get(hdr, ()):
                require(s in stop_set or is_strict_dom(reachable, hdr, s) or (is_loop and s == hdr), f"{name}@{pos}: merge header {hdr} does not dominate successor {s}")
            for b in reach_from_set(hdr, stop_set):
                require(b == hdr or is_strict_dom(reachable, hdr, b), f"{name}@{pos}: non-dominated block {b} in construct ({hdr}, {merge})")
            if is_loop:
                loop_hdrs.add(hdr)
                require(cont == hdr or is_strict_dom(reachable, hdr, cont), f"{name}@{pos}: loop header {hdr} does not dominate continue {cont}")
                bes = [u for u in reachable if u == hdr or is_strict_dom(reachable, hdr, u) for s in blocks.get(u, ()) if s == hdr]
                require(len(bes) == 1, f"{name}@{pos}: loop header {hdr} expected 1 structured back edge, found {len(bes)}")
                be = bes[0]
                require(be == cont or is_strict_dom(reachable, cont, be), f"{name}@{pos}: loop continue {cont} does not dominate back edge {be}")
                require(cont in reach_from(hdr, merge), f"{name}@{pos}: loop continue {cont} unreachable from {hdr} before {merge}")
                require(be in reach_from(cont, merge), f"{name}@{pos}: back edge {be} unreachable from {cont}")
                be_ss = blocks.get(be, [])
                require(bool(be_ss) and all(s in {hdr, merge} for s in be_ss), f"{name}@{pos}: back-edge block {be} exits outside header/merge")
                if cont != be:
                    for u in reach_from(cont, be):
                        if u == hdr:
                            for s in blocks.get(hdr, ()):
                                require(s == merge or be in reach_from(s, merge), f"{name}@{pos}: continue construct exits bypassing back edge {be}")
                        else:
                            uss = blocks.get(u, [])
                            require(bool(uss) and merge not in uss and hdr not in uss and be in reach_from(u, merge), f"{name}@{pos}: continue block {u} bypasses back edge {be}")
        for u in reachable:
            for v in blocks.get(u, ()):
                if v == u or is_strict_dom(reachable, v, u):
                    require(v in loop_hdrs, f"{name}: unstructured back edge {u} -> {v} without enclosing OpLoopMerge")
        dag_blocks = {
            u: [v for v in blocks.get(u, ()) if not (v in loop_hdrs and (v == u or is_strict_dom(reachable, v, u)))]
            for u in reachable
        }
        for u, dss in dag_blocks.items():
            if not dss:
                continue
            vis = set(dss)
            stack = list(dss)
            while stack:
                cur = stack.pop()
                for nxt in dag_blocks.get(cur, ()):
                    if nxt not in vis:
                        vis.add(nxt)
                        stack.append(nxt)
            require(u not in vis, f"{name}: irreducible/unstructured loop cycle at block {u}")
        for is_loop, hdr, merge, _cont, pos in merges:
            if hdr in reachable:
                il = None if is_loop else innermost_loop(reachable, hdr)
                stop_set = {merge, il[1], il[2]} if il is not None else {merge}
                require(
                    reach_from_set(hdr, stop_set, dag_blocks).isdisjoint(reach_from(merge, 0, dag_blocks)),
                    f"{name}@{pos}: construct ({hdr}, {merge}) bypasses merge in DAG",
                )
        for ub, db, pos in val_uses:
            if ub in reachable:
                require(db == ub or db == entry_lbl or is_strict_dom(reachable, db, ub), f"{name}@{pos}: def block {db} does not dominate use block {ub}")
        for ub, lt, lf, pos in unmerged_brcs:
            if ub not in reachable:
                continue
            il = innermost_loop(reachable, ub)
            require(il is not None, f"{name}@{pos}: unmerged OpBranchConditional outside loop")
            lh, lm, lc = il
            ok_be = (lt == lh or lf == lh) and lt in {lh, lm} and lf in {lh, lm}
            ok_lc = lt in {lm, lc} and lf in {lm, lc}
            require(ok_be or ok_lc, f"{name}@{pos}: unstructured unmerged OpBranchConditional ({lt}, {lf})")

    i = 5
    while i < len(words):
        w0 = words[i]
        wc, op = (w0 >> 16) & 0xFFFF, w0 & 0xFFFF
        if wc < 1 or i + wc > len(words):
            raise AssertionError(f"{name}@{i}: invalid word count wc={wc} op={op}")
        ops = tuple(words[i + 1 : i + wc])

        if in_fn and rem_params:
            require(op == OP_FN_PARAM and wc == 3, f"{name}@{i}: expected OpFunctionParameter, got op={op} wc={wc}")
            pty = get_type(ops[0], "fn_param_ty", i)
            require(pty == rem_params[0], f"{name}@{i}: OpFunctionParameter type mismatch {pty} vs {rem_params[0]}")
            def_id(ops[1], "param", (cur_fn, pty), i)
            rem_params.pop(0)
            i += wc
            continue

        if exp_lbl and op != OP_LABEL:
            raise AssertionError(f"{name}@{i}: expected OpLabel after OpFunction, got {op}")
        if exp_term == 1 and op != OP_BR_COND:
            raise AssertionError(f"{name}@{i}: expected OpBranchConditional after OpSelectionMerge, got {op}")
        if exp_term == 2 and op not in {OP_BRANCH, OP_BR_COND}:
            raise AssertionError(f"{name}@{i}: expected OpBranch or OpBranchConditional after OpLoopMerge, got {op}")

        if in_fn:
            if op == OP_FN_END:
                require(wc == 1 and bterm and not exp_lbl and exp_term == 0 and not rem_params, f"{name}@{i}: bad OpFunctionEnd")
                check_fn_cfg()
                in_fn = exp_lbl = bterm = in_entry = has_merge = False
                exp_term = 0
                cur_fn = cur_lbl = entry_lbl = 0
                cur_rty = None
                fn_lbls.clear()
                fn_lbl_order.clear()
                fn_lbl_refs.clear()
                blocks.clear()
                merges.clear()
                used_merges.clear()
                used_conts.clear()
                val_uses.clear()
                unmerged_brcs.clear()
                sec = 9
            elif op == OP_LABEL:
                require(wc == 2 and bterm, f"{name}@{i}: invalid OpLabel")
                lbl = ops[0]
                def_id(lbl, "label", cur_fn, i)
                fn_lbls.add(lbl)
                fn_lbl_order.append(lbl)
                if exp_lbl:
                    entry_lbl = lbl
                cur_lbl = lbl
                in_entry = exp_lbl
                exp_lbl = bterm = has_merge = False
                exp_term = 0
            elif bterm or op in {OP_FUNCTION, OP_FN_PARAM}:
                raise AssertionError(f"{name}@{i}: invalid opcode {op} in block")
            elif op == OP_VARIABLE:
                require(in_entry and wc == 4 and ops[2] == 7, f"{name}@{i}: misplaced/invalid Function OpVariable")
                n_lvars += 1
                require(n_lvars <= 524287, f"{name}@{i}: local variable count exceeds 524287")
                vty = get_type(ops[0], "var_type", i)
                require(ty_tag(vty) == "ptr" and ty_shape(vty)[1][0] == 7 and is_data_ty(ty_shape(vty)[1][1]), f"{name}@{i}: Function OpVariable type {vty} mismatch")
                def_id(ops[1], "lvar", (cur_fn, vty), i)
                exp_lbl = bterm = False
                exp_term = 0
            elif op == OP_SEL_MERGE:
                require(wc == 3 and not has_merge and ops[1] == 0, f"{name}@{i}: bad OpSelectionMerge")
                m = ops[0]
                chk_bound(m, "sel_merge", i)
                require(m != cur_lbl and m != entry_lbl and m not in used_merges and m not in used_conts, f"{name}@{i}: invalid OpSelectionMerge target {m}")
                used_merges.add(m)
                merges.append((False, cur_lbl, m, 0, i))
                fn_lbl_refs.append((m, i))
                exp_term = 1
                has_merge = True
                in_entry = False
            elif op == OP_LOOP_MERGE:
                require(wc == 4 and not has_merge and ops[2] == 0, f"{name}@{i}: bad OpLoopMerge")
                m, c = ops[0], ops[1]
                chk_bound(m, "loop_merge", i)
                chk_bound(c, "loop_cont", i)
                require(
                    m != cur_lbl and m != entry_lbl and c != entry_lbl and m != c
                    and m not in used_merges and m not in used_conts
                    and c not in used_merges and c not in used_conts,
                    f"{name}@{i}: invalid OpLoopMerge targets",
                )
                used_merges.add(m)
                used_conts.add(c)
                merges.append((True, cur_lbl, m, c, i))
                fn_lbl_refs.extend([(m, i), (c, i)])
                exp_term = 2
                has_merge = True
                in_entry = False
            elif op == OP_BRANCH:
                require(wc == 2, f"{name}@{i}: bad OpBranch")
                tgt = ops[0]
                chk_bound(tgt, "branch", i)
                require(tgt != entry_lbl, f"{name}@{i}: branch targeting entry block {entry_lbl}")
                fn_lbl_refs.append((tgt, i))
                blocks[cur_lbl] = [tgt]
                exp_term = 0
                has_merge = in_entry = False
                bterm = True
            elif op == OP_BR_COND:
                require(wc == 4, f"{name}@{i}: bad OpBranchConditional")
                cty = get_val_ty(ops[0], i)
                require(ty_tag(cty) == "bool", f"{name}@{i}: OpBranchConditional condition has type {cty}")
                lt, lf = ops[1], ops[2]
                chk_bound(lt, "br_true", i)
                chk_bound(lf, "br_false", i)
                require(lt != entry_lbl and lf != entry_lbl, f"{name}@{i}: OpBranchConditional targeting entry block")
                fn_lbl_refs.extend([(lt, i), (lf, i)])
                blocks[cur_lbl] = [lt, lf]
                if not has_merge:
                    unmerged_brcs.append((cur_lbl, lt, lf, i))
                exp_term = 0
                has_merge = in_entry = False
                bterm = True
            elif op == OP_RETURN:
                require(wc == 1 and cur_rty is not None and ty_tag(cur_rty) == "void", f"{name}@{i}: bad OpReturn")
                blocks[cur_lbl] = []
                bterm, in_entry = True, False
            elif op == OP_RETURN_VAL:
                require(wc == 2 and cur_rty is not None and ty_tag(cur_rty) != "void", f"{name}@{i}: bad OpReturnValue")
                vty = get_val_ty(ops[0], i)
                require(vty == cur_rty, f"{name}@{i}: OpReturnValue type mismatch {vty} vs {cur_rty}")
                blocks[cur_lbl] = []
                bterm, in_entry = True, False
            else:
                in_entry = False
                if op == OP_LOAD:
                    require(wc == 4, f"{name}@{i}: bad OpLoad")
                    rty = get_type(ops[0], "load_ty", i)
                    require(is_data_ty(rty), f"{name}@{i}: bad OpLoad result type {rty}")
                    _sc, pty = get_ptr_info(ops[2], i)
                    require(pty == rty, f"{name}@{i}: OpLoad type mismatch {rty} vs {pty}")
                    def_id(ops[1], "val", (cur_fn, (rty, cur_lbl)), i)
                elif op == OP_STORE:
                    require(wc == 3, f"{name}@{i}: bad OpStore")
                    sc, pty = get_ptr_info(ops[0], i)
                    require(sc in WRITABLE_SCS and is_data_ty(pty), f"{name}@{i}: OpStore to invalid/read-only pointer")
                    vty = get_val_ty(ops[1], i)
                    require(vty == pty, f"{name}@{i}: OpStore type mismatch {pty} vs {vty}")
                elif op == OP_ACCESS_CHAIN:
                    require(4 <= wc <= 259, f"{name}@{i}: bad OpAccessChain")
                    rty = get_type(ops[0], "ac_ty", i)
                    require(ty_tag(rty) == "ptr", f"{name}@{i}: OpAccessChain result {rty} is not a pointer")
                    bsc, cur_t = get_ptr_info(ops[2], i)
                    require(ty_shape(rty)[1][0] == bsc, f"{name}@{i}: OpAccessChain storage class mismatch")
                    for idx_id in ops[3:]:
                        ity = get_val_ty(idx_id, i)
                        require(is_int_ty(ity), f"{name}@{i}: OpAccessChain non-int index {ity}")
                        ct = ty_tag(cur_t)
                        if ct == "arr":
                            ety, alen = ty_shape(cur_t)[1]
                            if defs[idx_id][0] == "const":
                                cty_i, cval_i = defs[idx_id][1]  # type: ignore[misc]
                                require(is_nonneg_int_const(cty_i, cval_i) and cval_i < alen, f"{name}@{i}: array index OOB")
                            cur_t = ety
                        elif ct == "rtarr":
                            cur_t = ty_shape(cur_t)[1]
                        elif ct == "vec":
                            ety, vcnt = ty_shape(cur_t)[1]
                            if defs[idx_id][0] == "const":
                                cty_i, cval_i = defs[idx_id][1]  # type: ignore[misc]
                                require(is_nonneg_int_const(cty_i, cval_i) and cval_i < vcnt, f"{name}@{i}: vector index OOB")
                            cur_t = ety
                        elif ct == "struct":
                            cty_i, cval = get_const(idx_id, "ac_struct_idx", i)
                            members = ty_shape(cur_t)[1][0]
                            require(is_nonneg_int_const(cty_i, cval) and cval < len(members), f"{name}@{i}: struct index {cval} OOB")
                            cur_t = members[cval]
                        else:
                            raise AssertionError(f"{name}@{i}: cannot OpAccessChain into {cur_t}")
                    require(cur_t == ty_shape(rty)[1][1], f"{name}@{i}: OpAccessChain pointee {cur_t} != {ty_shape(rty)[1][1]}")
                    def_id(ops[1], "val", (cur_fn, (rty, cur_lbl)), i)
                elif op == OP_SELECT:
                    require(wc == 6, f"{name}@{i}: bad OpSelect")
                    rty = get_type(ops[0], "sel_ty", i)
                    cty = get_val_ty(ops[2], i)
                    tty = get_val_ty(ops[3], i)
                    fty = get_val_ty(ops[4], i)
                    if is_scalar_ty(rty):
                        require(ty_tag(cty) == "bool", f"{name}@{i}: scalar OpSelect non-bool condition {cty}")
                    elif ty_tag(rty) == "vec":
                        require(
                            ty_tag(cty) == "vec" and ty_tag(ty_shape(cty)[1][0]) == "bool"
                            and ty_shape(cty)[1][1] == ty_shape(rty)[1][1],
                            f"{name}@{i}: vector OpSelect condition {cty} mismatch for {rty}",
                        )
                    else:
                        raise AssertionError(f"{name}@{i}: invalid OpSelect result type {rty}")
                    require(tty == rty and fty == rty, f"{name}@{i}: OpSelect operand type mismatch")
                    def_id(ops[1], "val", (cur_fn, (rty, cur_lbl)), i)
                elif op == OP_FN_CALL:
                    require(wc >= 4, f"{name}@{i}: bad OpFunctionCall")
                    rty = get_type(ops[0], "call_ret_ty", i)
                    require(ty_tag(rty) == "void" or is_data_ty(rty), f"{name}@{i}: bad OpFunctionCall result type {rty}")
                    callee_id = ops[2]
                    chk_bound(callee_id, "call_fn", i)
                    f_ent = defs.get(callee_id)
                    require(
                        f_ent is not None and f_ent[0] == "fn" and callee_id != cur_fn and callee_id != entry_fn,
                        f"{name}@{i}: invalid callee {callee_id}",
                    )
                    frty, fn_ty = f_ent[1]  # type: ignore[misc]
                    ptys = ty_shape(fn_ty)[1][1]
                    require(frty == rty and len(ops[3:]) == len(ptys), f"{name}@{i}: OpFunctionCall signature mismatch")
                    for arg_id, pty in zip(ops[3:], ptys):
                        require(get_val_ty(arg_id, i) == pty, f"{name}@{i}: OpFunctionCall arg type mismatch")
                    def_id(ops[1], "val", (cur_fn, (rty, cur_lbl)), i)
                elif op == OP_EXT_INST:
                    require(wc >= 6, f"{name}@{i}: bad OpExtInst")
                    rty = get_type(ops[0], "ext_ty", i)
                    require(ty_tag(rty) == "f32", f"{name}@{i}: bad OpExtInst result type {rty}")
                    chk_bound(ops[2], "ext_set", i)
                    require(defs.get(ops[2], ("",))[0] == "ext", f"{name}@{i}: bad OpExtInst set")
                    ext_op = ops[3]
                    require({31: 6, 79: 7, 80: 7, 50: 8}.get(ext_op) == wc, f"{name}@{i}: unsupported ext_op={ext_op} wc={wc}")
                    for ref in ops[4:]:
                        require(get_val_ty(ref, i) == rty, f"{name}@{i}: OpExtInst f32 arg type mismatch")
                    def_id(ops[1], "val", (cur_fn, (rty, cur_lbl)), i)
                elif op == OP_CTRL_BARRIER:
                    require(wc == 4, f"{name}@{i}: bad OpControlBarrier")
                    t0, v0 = get_const(ops[0], "barrier_exec_scope", i)
                    t1, v1 = get_const(ops[1], "barrier_mem_scope", i)
                    t2, v2 = get_const(ops[2], "barrier_mem_sem", i)
                    require(is_int_ty(t0) and v0 in EXEC_SCOPES, f"{name}@{i}: invalid OpControlBarrier exec scope {v0}")
                    require(is_int_ty(t1) and is_int_ty(t2) and is_valid_mem_scope_and_sem(v1, v2), f"{name}@{i}: invalid OpControlBarrier mem scope/sem ({v1}, {v2})")
                elif op == OP_ATOMIC_IADD:
                    require(wc == 7, f"{name}@{i}: bad OpAtomicIAdd")
                    rty = get_type(ops[0], "atomic_ty", i)
                    sc, pty = get_ptr_info(ops[2], i)
                    s_ty, s_val = get_const(ops[3], "atomic_scope", i)
                    m_ty, m_val = get_const(ops[4], "atomic_sem", i)
                    vty = get_val_ty(ops[5], i)
                    require(
                        is_int_ty(rty) and sc in ATOMIC_SCS and pty == rty
                        and is_int_ty(s_ty) and is_int_ty(m_ty) and is_valid_mem_scope_and_sem(s_val, m_val)
                        and vty == rty,
                        f"{name}@{i}: bad OpAtomicIAdd",
                    )
                    def_id(ops[1], "val", (cur_fn, (rty, cur_lbl)), i)
                elif op in {OP_BITCAST, OP_CVT_F2U, OP_CVT_F2S, OP_CVT_S2F, OP_CVT_U2F}:
                    require(wc == 4, f"{name}@{i}: bad unary/cast opcode {op}")
                    rty = get_type(ops[0], "un_ty", i)
                    aty = get_val_ty(ops[2], i)
                    if op == OP_BITCAST:
                        require(is_scalar_num_ty(rty) and is_scalar_num_ty(aty), f"{name}@{i}: bad OpBitcast types {aty} -> {rty}")
                    elif op == OP_CVT_F2U:
                        require(ty_tag(rty) == "u32" and ty_tag(aty) == "f32", f"{name}@{i}: bad OpConvertFToU")
                    elif op == OP_CVT_F2S:
                        require(ty_tag(rty) == "i32" and ty_tag(aty) == "f32", f"{name}@{i}: bad OpConvertFToS")
                    elif op == OP_CVT_S2F:
                        require(ty_tag(rty) == "f32" and ty_tag(aty) == "i32", f"{name}@{i}: bad OpConvertSToF")
                    else:
                        require(ty_tag(rty) == "f32" and ty_tag(aty) == "u32", f"{name}@{i}: bad OpConvertUToF")
                    def_id(ops[1], "val", (cur_fn, (rty, cur_lbl)), i)
                elif wc == 5:
                    rty = get_type(ops[0], "bin_ty", i)
                    aty = get_val_ty(ops[2], i)
                    bty = get_val_ty(ops[3], i)
                    if op in INT_BIN_OPS:
                        require(is_int_ty(rty) and is_int_ty(aty) and is_int_ty(bty), f"{name}@{i}: int binop type mismatch")
                    elif op in FLT_BIN_OPS:
                        require(ty_tag(rty) == "f32" and aty == rty and bty == rty, f"{name}@{i}: float binop type mismatch")
                    elif op in {OP_LOG_AND, OP_LOG_OR}:
                        require(ty_tag(rty) == "bool" and aty == rty and bty == rty, f"{name}@{i}: logical op type mismatch")
                    elif op in INT_CMP_OPS:
                        require(ty_tag(rty) == "bool" and is_int_ty(aty) and is_int_ty(bty), f"{name}@{i}: int cmp type mismatch")
                    elif op in FLT_CMP_OPS:
                        require(ty_tag(rty) == "bool" and ty_tag(aty) == "f32" and bty == aty, f"{name}@{i}: float cmp type mismatch")
                    else:
                        raise AssertionError(f"{name}@{i}: unsupported function opcode {op}")
                    def_id(ops[1], "val", (cur_fn, (rty, cur_lbl)), i)
                else:
                    raise AssertionError(f"{name}@{i}: unsupported function opcode {op}")
        elif op == OP_CAPABILITY:
            require(sec == 0 and wc == 2 and ops[0] in {1, 4464}, f"{name}@{i}: bad OpCapability")
            if ops[0] == 1:
                has_shader = True
            else:
                has_denorm = True
        elif op == OP_EXTENSION:
            require(sec <= 1 and wc >= 2, f"{name}@{i}: bad OpExtension")
            rest_s, ext_name = _decode_spv_str(ops, f"{name}@{i}")
            require(len(rest_s) == 0 and ext_name == "SPV_KHR_float_controls", f"{name}@{i}: unsupported OpExtension {ext_name!r}")
            has_fc_ext = True
            sec = 1
        elif op == OP_EXT_IMPORT:
            require(sec <= 2 and wc >= 3, f"{name}@{i}: bad OpExtInstImport")
            rest_s, ext_name = _decode_spv_str(ops[1:], f"{name}@{i}")
            require(len(rest_s) == 0 and ext_name == "GLSL.std.450", f"{name}@{i}: unsupported OpExtInstImport {ext_name!r}")
            def_id(ops[0], "ext", 0, i)
            sec = 2
        elif op == OP_MEM_MODEL:
            require(sec <= 3 and not has_mem and wc == 3 and ops == (0, 1), f"{name}@{i}: bad OpMemoryModel")
            has_mem, sec = True, 3
        elif op == OP_ENTRY_POINT:
            require(sec <= 4 and entry_fn == 0 and wc >= 4 and ops[0] == 5, f"{name}@{i}: bad/duplicate OpEntryPoint")
            chk_bound(ops[1], "entry_point", i)
            entry_fn = ops[1]
            fn_refs.append((entry_fn, i))
            ifaces, _ = _decode_spv_str(ops[2:], f"{name}@{i}")
            require(len(set(ifaces)) == len(ifaces), f"{name}@{i}: duplicate OpEntryPoint interface variable")
            for iface in ifaces:
                chk_bound(iface, "iface", i)
                entry_ifaces.add(iface)
            sec = 4
        elif op == OP_EXEC_MODE:
            require(sec <= 5 and wc >= 3 and entry_fn > 0 and ops[0] == entry_fn, f"{name}@{i}: bad OpExecutionMode")
            fn_refs.append((ops[0], i))
            if ops[1] == 17:
                require(
                    not has_localsize
                    and wc == 6
                    and 0 < ops[2] <= 0xFFFFFFFF
                    and 0 < ops[3] <= 0xFFFFFFFF
                    and 0 < ops[4] <= 0xFFFFFFFF
                    and ops[2] * ops[3] * ops[4] <= 0xFFFFFFFF,
                    f"{name}@{i}: bad/duplicate LocalSize",
                )
                has_localsize = True
            elif ops[1] == 4459:
                require(wc == 4 and not has_denorm_mode and has_denorm and has_fc_ext and ops[2] == 32, f"{name}@{i}: bad/duplicate DenormPreserve")
                has_denorm_mode = True
            else:
                raise AssertionError(f"{name}@{i}: unsupported execution mode {ops[1]}")
            sec = 5
        elif op == OP_DECORATE:
            require(sec <= 6 and wc >= 3, f"{name}@{i}: bad OpDecorate")
            chk_bound(ops[0], "decorate", i)
            require((ops[0], ops[1]) not in seen_dec_keys, f"{name}@{i}: duplicate decoration {ops[1]} on {ops[0]}")
            seen_dec_keys.add((ops[0], ops[1]))
            if ops[1] in {2, 42}:
                require(wc == 3, f"{name}@{i}: bad OpDecorate wc for dec={ops[1]}")
                dval = 0
            elif ops[1] == 6:
                require(wc == 4 and ops[2] >= 4 and (ops[2] & 3) == 0, f"{name}@{i}: bad ArrayStride")
                dval = ops[2]
            elif ops[1] == 11:
                require(wc == 4 and ops[2] in BUILTINS and ops[2] not in seen_builtins, f"{name}@{i}: invalid/duplicate BuiltIn")
                seen_builtins.add(ops[2])
                dval = ops[2]
            elif ops[1] in {33, 34}:
                require(wc == 4, f"{name}@{i}: bad OpDecorate wc for dec={ops[1]}")
                dval = ops[2]
            else:
                raise AssertionError(f"{name}@{i}: unsupported decoration {ops[1]}")
            decs.append((ops[0], ops[1], dval, i))
            sec = 6
        elif op == OP_MEM_DECORATE:
            require(sec <= 6 and wc == 5 and ops[2] == 35 and (ops[3] & 3) == 0, f"{name}@{i}: bad OpMemberDecorate")
            chk_bound(ops[0], "member_decorate", i)
            require((ops[0], ops[1]) not in seen_mdec_keys, f"{name}@{i}: duplicate OpMemberDecorate on {ops[0]}[{ops[1]}]")
            seen_mdec_keys.add((ops[0], ops[1]))
            mdecs.append((ops[0], ops[1], ops[3], i))
            sec = 6
        elif sec <= 7 and op in {OP_TYPE_VOID, OP_TYPE_BOOL, OP_TYPE_INT, OP_TYPE_FLOAT, OP_TYPE_VEC, OP_TYPE_ARRAY, OP_TYPE_RTARR, OP_TYPE_STRUCT, OP_TYPE_PTR, OP_TYPE_FN, OP_CONSTANT, OP_VARIABLE}:
            if op == OP_TYPE_VOID:
                require(wc == 2, f"{name}@{i}: bad void type")
                def_nonagg_type(ops[0], ("void",), i)
            elif op == OP_TYPE_BOOL:
                require(wc == 2, f"{name}@{i}: bad bool type")
                def_nonagg_type(ops[0], ("bool",), i)
            elif op == OP_TYPE_INT:
                require(wc == 4 and ops[1] == 32 and ops[2] in {0, 1}, f"{name}@{i}: bad OpTypeInt")
                def_nonagg_type(ops[0], ("u32",) if ops[2] == 0 else ("i32",), i)
            elif op == OP_TYPE_FLOAT:
                require(wc == 3 and ops[1] == 32, f"{name}@{i}: bad OpTypeFloat")
                def_nonagg_type(ops[0], ("f32",), i)
            elif op == OP_TYPE_VEC:
                require(wc == 4, f"{name}@{i}: bad OpTypeVector wc")
                ety = get_type(ops[1], "vec_comp", i)
                require(is_scalar_ty(ety) and 2 <= ops[2] <= 4, f"{name}@{i}: bad OpTypeVector")
                def_nonagg_type(ops[0], ("vec", (ety, ops[2])), i)
            elif op == OP_TYPE_ARRAY:
                require(wc == 4, f"{name}@{i}: bad OpTypeArray wc")
                ety = get_type(ops[1], "arr_elem", i)
                lty, lval = get_const(ops[2], "arr_len", i)
                require(is_data_ty(ety) and is_int_ty(lty) and lval > 0 and is_nonneg_int_const(lty, lval), f"{name}@{i}: bad OpTypeArray")
                def_id(ops[0], "type", (ops[0], ("arr", (ety, lval))), i)
            elif op == OP_TYPE_RTARR:
                require(wc == 3, f"{name}@{i}: bad OpTypeRuntimeArray wc")
                ety = get_type(ops[1], "rtarr_elem", i)
                require(is_data_ty(ety), f"{name}@{i}: bad OpTypeRuntimeArray")
                def_id(ops[0], "type", (ops[0], ("rtarr", ety)), i)
            elif op == OP_TYPE_STRUCT:
                require(2 <= wc <= 16385, f"{name}@{i}: bad OpTypeStruct")
                mtys = tuple(get_type(ref, "struct_fld", i) for ref in ops[1:])
                saw_rt = False
                max_d = 0
                for idx_m, mt in enumerate(mtys):
                    require(not saw_rt, f"{name}@{i}: runtime array must be last struct member")
                    if is_data_ty(mt):
                        if ty_tag(mt) == "struct":
                            max_d = max(max_d, ty_shape(mt)[1][2])
                        continue
                    if ty_tag(mt) == "rtarr" and idx_m == len(mtys) - 1:
                        saw_rt = True
                    else:
                        raise AssertionError(f"{name}@{i}: invalid struct member type {mt}")
                sdepth = max_d + 1
                require(sdepth <= 255, f"{name}@{i}: OpTypeStruct nesting depth {sdepth} exceeds 255")
                def_id(ops[0], "type", (ops[0], ("struct", (mtys, not saw_rt, sdepth))), i)
            elif op == OP_TYPE_FN:
                require(3 <= wc <= 258, f"{name}@{i}: bad OpTypeFunction")
                rty = get_type(ops[1], "fn_ret", i)
                ptys = tuple(get_type(ref, "fn_param", i) for ref in ops[2:])
                require((ty_tag(rty) == "void" or is_data_ty(rty)) and all(is_data_ty(pt) for pt in ptys), f"{name}@{i}: invalid fn type")
                def_nonagg_type(ops[0], ("fn", (rty, ptys)), i)
            elif op == OP_TYPE_PTR:
                require(wc == 4, f"{name}@{i}: bad OpTypePointer wc")
                pty = get_type(ops[2], "ptr_pointee", i)
                require(
                    ops[1] in (GLOBAL_SCS | {7}) and (is_ptr_pointee_ty(pty) if ops[1] == 12 else is_data_ty(pty)),
                    f"{name}@{i}: bad OpTypePointer",
                )
                def_id(ops[0], "type", (ops[0], ("ptr", (ops[1], pty))), i)
            elif op == OP_CONSTANT:
                require(wc == 4, f"{name}@{i}: bad OpConstant wc")
                cty = get_type(ops[0], "const_ty", i)
                require(is_scalar_num_ty(cty), f"{name}@{i}: bad OpConstant")
                def_id(ops[1], "const", (cty, ops[2]), i)
            else:
                require(wc == 4, f"{name}@{i}: bad global OpVariable wc")
                n_gvars += 1
                require(n_gvars <= 65535, f"{name}@{i}: global variable count exceeds 65535")
                vty = get_type(ops[0], "gvar_ty", i)
                require(ops[2] in GLOBAL_SCS and ty_tag(vty) == "ptr" and ty_shape(vty)[1][0] == ops[2], f"{name}@{i}: bad global OpVariable")
                pty = ty_shape(vty)[1][1]
                if ops[2] in {9, 12}:
                    require(ty_tag(pty) == "struct", f"{name}@{i}: global SSBO/PushConstant OpVariable must point to struct")
                elif ops[2] == 1:
                    require(is_data_ty(pty) and not ty_has_bool(pty), f"{name}@{i}: Input OpVariable forbids Bool or unsized type {pty}")
                else:
                    require(is_data_ty(pty), f"{name}@{i}: global OpVariable unsized pointee {pty}")
                def_id(ops[1], "var", vty, i)
            sec = 7
        elif op == OP_FUNCTION:
            require(sec <= 9 and wc == 5 and ops[2] == 0, f"{name}@{i}: bad OpFunction")
            rty = get_type(ops[0], "fn_ret_ty", i)
            fty = get_type(ops[3], "fn_ty", i)
            require(ty_tag(fty) == "fn" and ty_shape(fty)[1][0] == rty, f"{name}@{i}: OpFunction signature mismatch")
            def_id(ops[1], "fn", (rty, fty), i)
            cur_fn = ops[1]
            cur_rty = rty
            rem_params = list(ty_shape(fty)[1][1])
            in_fn = exp_lbl = bterm = has_fn = True
            exp_term = 0
            in_entry = has_merge = False
            cur_lbl = entry_lbl = 0
            sec = 8
        else:
            raise AssertionError(f"{name}@{i}: unexpected top-level opcode {op}")
        i += wc

    require(
        not (in_fn or exp_lbl or exp_term or rem_params)
        and has_shader and has_mem and entry_fn > 0 and has_localsize and has_fn
        and len(used_pc_vars) <= 1
        and (not has_denorm or has_fc_ext)
        and (not has_denorm_mode or (has_denorm and has_fc_ext)),
        f"{name}: incomplete SPIR-V module",
    )
    for ref, pos in fn_refs:
        ent = defs.get(ref)
        require(
            ent is not None and ent[0] == "fn"
            and ty_tag(ent[1][0]) == "void" and ty_tag(ent[1][1]) == "fn"  # type: ignore[index]
            and ty_shape(ent[1][1])[1][0] == ent[1][0] and not ty_shape(ent[1][1])[1][1],  # type: ignore[index]
            f"{name}@{pos}: target {ref} is not a void() entry function",
        )
    for ref in entry_ifaces:
        ent = defs.get(ref)
        require(ent is not None and ent[0] == "var" and ty_tag(ent[1]) == "ptr" and ty_shape(ent[1])[1][0] == 1, f"{name}: interface {ref} is not an Input variable")  # type: ignore[arg-type]
    for ref, pos in used_in_vars:
        require(ref in entry_ifaces, f"{name}@{pos}: Input variable {ref} missing from OpEntryPoint")

    dec_kinds: dict[tuple[int, int], list[int]] = {}
    for ref, dk, dval, _pos in decs:
        dec_kinds.setdefault((ref, dk), []).append(dval)

    def ty_contains_block(ty: tuple) -> bool:
        tg = ty_tag(ty)
        if tg == "struct":
            return (ty_id(ty), 2) in dec_kinds or any(ty_contains_block(m) for m in ty_shape(ty)[1][0])
        if tg == "arr":
            return ty_contains_block(ty_shape(ty)[1][0])
        if tg == "rtarr":
            return ty_contains_block(ty_shape(ty)[1])
        return False

    for ref, dk, dval, pos in decs:
        ent = defs.get(ref)
        require(ent is not None, f"{name}@{pos}: decorate target {ref} undefined")
        kind, info = ent
        if dk == 2:
            require(
                kind == "type" and ty_tag(info) == "struct"  # type: ignore[arg-type]
                and not any(ty_contains_block(m) for m in ty_shape(info)[1][0]),  # type: ignore[arg-type]
                f"{name}@{pos}: Block target {ref} is not a valid non-nested Block struct",
            )
        elif dk == 42:
            require(kind == "val" and ty_tag(info[1][0]) == "f32", f"{name}@{pos}: NoContraction target {ref} is not f32 val")  # type: ignore[index]
        elif dk == 6:
            require(kind == "type" and ty_tag(info) in {"arr", "rtarr"}, f"{name}@{pos}: ArrayStride target {ref} is not array")  # type: ignore[arg-type]
            ety = ty_shape(info)[1][0] if ty_tag(info) == "arr" else ty_shape(info)[1]  # type: ignore[arg-type]
            require(dval >= elem_min_stride(ety) and (dval & 3) == 0, f"{name}@{pos}: bad ArrayStride {dval}")
        elif dk == 11:
            require(kind == "var" and ty_tag(info) == "ptr", f"{name}@{pos}: BuiltIn target {ref} is not var")  # type: ignore[arg-type]
            vsc, vpty = ty_shape(info)[1]  # type: ignore[arg-type]
            require(
                vsc == 1 and ty_tag(vpty) == "vec" and ty_tag(ty_shape(vpty)[1][0]) == "u32" and ty_shape(vpty)[1][1] == 3,
                f"{name}@{pos}: BuiltIn var {ref} must be Input vec3(u32)",
            )
        elif dk in {33, 34}:
            require(kind == "var" and ty_tag(info) == "ptr" and ty_shape(info)[1][0] == 12, f"{name}@{pos}: Binding/Set target {ref} must be StorageBuffer var")  # type: ignore[arg-type]
        else:
            raise AssertionError(f"{name}@{pos}: unsupported decoration {dk}")

    mdec_offsets: dict[tuple[int, int], int] = {}
    for ref, midx, off, pos in mdecs:
        ent = defs.get(ref)
        require(ent is not None and ent[0] == "type" and ty_tag(ent[1]) == "struct" and midx < len(ty_shape(ent[1])[1][0]), f"{name}@{pos}: invalid OpMemberDecorate target {ref}[{midx}]")  # type: ignore[arg-type]
        mdec_offsets[(ref, midx)] = off

    def layout_info(ty: tuple, is_top_block: bool, base_off: int) -> tuple[int, int, bool]:
        tg = ty_tag(ty)
        if tg in {"u32", "i32", "f32"}:
            require(not is_top_block, f"{name}: non-struct {ty_id(ty)} cannot be Block")
            return 4, 4, False
        if tg == "vec":
            require(not is_top_block, f"{name}: vector {ty_id(ty)} cannot be Block")
            ety, cnt = ty_shape(ty)[1]  # type: ignore[misc]
            require(is_scalar_num_ty(ety), f"{name}: bool vector {ty_id(ty)} forbidden in interface block")
            al = 8 if cnt == 2 else 16
            sz = 4 * cnt
            require((base_off & 15) + sz <= 16, f"{name}: vector {ty_id(ty)} at offset {base_off} straddles 16-byte boundary")
            return al, sz, False
        if tg == "arr":
            require(not is_top_block, f"{name}: array {ty_id(ty)} cannot be Block")
            ety, cnt = ty_shape(ty)[1]  # type: ignore[misc]
            strides = dec_kinds.get((ty_id(ty), 6))
            require(strides is not None, f"{name}: array {ty_id(ty)} missing ArrayStride")
            stride = strides[0]
            e_al, e_sz, e_rt = layout_info(ety, False, base_off)
            require(not e_rt and cnt <= 0xFFFFFFFF and stride <= 0xFFFFFFFF, f"{name}: invalid array {ty_id(ty)} layout")
            if cnt > 1 and e_al == 8 and (stride & 15) != 0:
                layout_info(ety, False, base_off + 8)
            require(stride >= e_sz and (stride & (e_al - 1)) == 0, f"{name}: array {ty_id(ty)} bad ArrayStride {stride}")
            raw_sz = (cnt - 1) * stride + e_sz
            mask = e_al - 1
            require(raw_sz + mask <= 0xFFFFFFFFFFFFFFFF, f"{name}: array {ty_id(ty)} size overflow")
            arr_sz = (raw_sz + mask) & ~mask
            return e_al, arr_sz, False
        if tg == "rtarr":
            require(not is_top_block, f"{name}: runtime array {ty_id(ty)} cannot be Block")
            ety = ty_shape(ty)[1]  # type: ignore[assignment]
            strides = dec_kinds.get((ty_id(ty), 6))
            require(strides is not None, f"{name}: rtarr {ty_id(ty)} missing ArrayStride")
            stride = strides[0]
            e_al, e_sz, e_rt = layout_info(ety, False, base_off)
            require(not e_rt, f"{name}: invalid rtarr {ty_id(ty)} element")
            if e_al == 8 and (stride & 15) != 0:
                layout_info(ety, False, base_off + 8)
            require(stride >= e_sz and (stride & (e_al - 1)) == 0, f"{name}: rtarr {ty_id(ty)} bad ArrayStride {stride}")
            return e_al, 0, True
        if tg == "struct":
            sid = ty_id(ty)
            has_blk = (sid, 2) in dec_kinds
            require(has_blk == is_top_block, f"{name}: struct {sid} Block decoration mismatch")
            members = ty_shape(ty)[1][0]  # type: ignore[index]
            cur_al, max_end, has_rt = 4, 0, False
            seen_ivs: list[tuple[int, int, bool]] = []
            for midx, mty in enumerate(members):
                off = mdec_offsets.get((sid, midx))
                require(off is not None, f"{name}: struct {sid} member {midx} missing Offset")
                m_base = base_off + off
                require(m_base <= 0xFFFFFFFFFFFFFFFF, f"{name}: struct {sid} member {midx} offset overflow")
                m_al, m_sz, m_rt = layout_info(mty, False, m_base)
                if ty_tag(mty) != "vec":
                    require((off & (m_al - 1)) == 0, f"{name}: struct {sid} member {midx} offset {off} not aligned to {m_al}")
                m_end = off + m_sz
                require(m_end <= 0xFFFFFFFFFFFFFFFF, f"{name}: struct {sid} member {midx} size overflow")
                for o2, s2, r2 in seen_ivs:
                    e1, e2 = m_end, o2 + s2
                    ov = (r2 or off < e2) if m_rt else ((o2 < e1) if r2 else (off < e2 and o2 < e1))
                    require(not ov, f"{name}: struct {sid} member {midx} offset {off} overlaps member at {o2}")
                seen_ivs.append((off, m_sz, m_rt))
                cur_al = max(cur_al, m_al)
                max_end = max(max_end, m_end)
                has_rt = has_rt or m_rt
            if not has_rt:
                mask = cur_al - 1
                require(max_end + mask <= 0xFFFFFFFFFFFFFFFF, f"{name}: struct {sid} aligned size overflow")
                max_end = (max_end + mask) & ~mask
            return cur_al, max_end, has_rt
        raise AssertionError(f"{name}: forbidden interface block type {ty}")

    mdec_structs = {ref for ref, _midx in mdec_offsets}

    def ty_has_explicit_layout(ty: tuple) -> bool:
        tg = ty_tag(ty)
        if tg == "struct":
            sid = ty_id(ty)
            return (
                (sid, 2) in dec_kinds
                or sid in mdec_structs
                or any(ty_has_explicit_layout(m) for m in ty_shape(ty)[1][0])
            )
        if tg == "arr":
            return (ty_id(ty), 6) in dec_kinds or ty_has_explicit_layout(ty_shape(ty)[1][0])
        if tg == "rtarr":
            return (ty_id(ty), 6) in dec_kinds or ty_has_explicit_layout(ty_shape(ty)[1])
        return False

    for gid, (kind, info) in defs.items():
        if kind == "var" and ty_tag(info) == "ptr":  # type: ignore[arg-type]
            sc, st_ty = ty_shape(info)[1]  # type: ignore[arg-type]
            if sc == 12:
                require((gid, 33) in dec_kinds and (gid, 34) in dec_kinds, f"{name}: SSBO var {gid} missing Binding/DescriptorSet")
                layout_info(st_ty, True, 0)
            elif sc == 9:
                _al, _sz, has_rt = layout_info(st_ty, True, 0)
                require(not has_rt, f"{name}: PushConstant struct cannot contain RuntimeArray")
            elif sc == 4:
                require(not ty_has_explicit_layout(st_ty), f"{name}: Workgroup var {gid} forbids explicit layout decorations")


def validate_spirv_file(path: Path) -> None:
    data = path.read_bytes()
    require(len(data) >= 20 and len(data) % 4 == 0, f"{path.name}: bad SPIR-V byte length {len(data)}")
    words = struct.unpack(f"<{len(data) // 4}I", data)
    validate_spirv_words(words, path.name)


def verify_spirv_validator_mutations(out_dir: Path, spirv_val: str | None = None) -> int:
    """Confirm validate_spirv_words (and external spirv-val when installed) reject every malformed mutation."""
    def load_words(filename: str) -> list[int]:
        data = (out_dir / filename).read_bytes()
        words = list(struct.unpack(f"<{len(data) // 4}I", data))
        validate_spirv_words(words, filename)
        return words

    def find_op(words: list[int], op_code: int, start: int = 5) -> int:
        idx = start
        while idx < len(words):
            w0 = words[idx]
            if (w0 & 0xFFFF) == op_code:
                return idx
            idx += w0 >> 16
        raise AssertionError(f"opcode {op_code} not found")

    base = load_words("vadd.spv")
    red = load_words("reduce.spv")
    mat = load_words("matmul.spv")
    den = load_words("f32_denorm.spv")
    mandel = load_words("mandelbrot.spv")
    rcp_sq = load_words("f32_rcp_sqrt.spv")

    p_ent = find_op(base, 15)
    p_exti = find_op(base, 11)
    p_mem = find_op(base, 14)
    p_exec = find_op(base, 16)
    p_var = find_op(base, 59)
    p_ti32 = find_op(base, 21)
    while (base[p_ti32] & 0xFFFF) != 21 or base[p_ti32 + 3] != 1:
        p_ti32 = find_op(base, 21, p_ti32 + (base[p_ti32] >> 16))
    p_c0 = find_op(base, 43)
    p_tvec = find_op(base, 23)
    p_rtarr = find_op(base, 29)
    p_tst = find_op(base, 30)
    p_sb_var = p_var
    while (base[p_sb_var] & 0xFFFF) != 59 or base[p_sb_var + 3] != 12:
        p_sb_var = find_op(base, 59, p_sb_var + (base[p_sb_var] >> 16))
    p_mdec = find_op(base, 72)
    p_dec_bi = find_op(base, 71)
    while base[p_dec_bi + 2] != 11:
        p_dec_bi = find_op(base, 71, p_dec_bi + (base[p_dec_bi] >> 16))
    p_dec_stride = find_op(base, 71)
    while base[p_dec_stride + 2] != 6:
        p_dec_stride = find_op(base, 71, p_dec_stride + (base[p_dec_stride] >> 16))
    p_fn = find_op(base, 54)
    p_lbl = find_op(base, 248)
    p_ac = find_op(base, 65)
    p_load = find_op(base, 61)
    p_iadd = find_op(base, 128)
    p_store = find_op(base, 62)
    p_selm = find_op(base, 247)
    p_brc = find_op(base, 250)
    p_br = find_op(base, 249)
    p_ret = find_op(base, 253)
    p_fn_end = find_op(base, 56)
    p_br_lbl = p_lbl
    idx_scan = p_lbl
    while idx_scan < p_br:
        if (base[idx_scan] & 0xFFFF) == 248:
            p_br_lbl = idx_scan
        idx_scan += base[idx_scan] >> 16

    bound = base[3]
    ent_wc = base[p_ent] >> 16
    hdr_lbl = base[p_lbl + 1]
    br_blk_lbl = base[p_br_lbl + 1]
    iadd_res = base[p_iadd + 2]
    ac_ptr = base[p_ac + 2]
    store_ptr = base[p_store + 1]
    tvec_wc = base[p_tvec] >> 16
    i32_tid = base[p_ti32 + 1]
    u32_c0_id = base[p_c0 + 2]
    rtarr_id = base[p_rtarr + 1]
    ssbo_st_id = base[p_tst + 1]
    ssbo_var_id = base[p_sb_var + 2]
    p_dec_blk = find_op(base, 71)
    while base[p_dec_blk + 1] != ssbo_st_id or base[p_dec_blk + 2] != 2:
        p_dec_blk = find_op(base, 71, p_dec_blk + (base[p_dec_blk] >> 16))
    require(base[p_ent + ent_wc - 3] == 13, "unexpected entry interface layout in vadd.spv")

    # Helpers on reduce.spv, matmul.spv, f32_denorm.spv, and f32_rcp_sqrt.spv for Round-4/5 mutations
    r_fn = find_op(red, 54)
    r_lm = find_op(red, 246)
    require((red[r_lm + 4] & 0xFFFF) == 250, "expected OpBranchConditional after OpLoopMerge in reduce.spv")
    r_hdr_cond = red[r_lm + 5]
    r_cont_lbl = red[r_lm + 2]
    r_merge_lbl = red[r_lm + 1]
    r_idx = r_lm
    while not ((red[r_idx] & 0xFFFF) == 248 and red[r_idx + 1] == r_cont_lbl):
        r_idx += red[r_idx] >> 16
    r_cont_br = find_op(red, 249, r_idx)
    r_hdr_lbl = red[r_cont_br + 1]

    r_c1_pos = find_op(red, 43)
    while red[r_c1_pos + 3] != 1:
        r_c1_pos = find_op(red, 43, r_c1_pos + 4)
    r_c1_id = red[r_c1_pos + 2]
    r_tarr = find_op(red, 28)
    r_wg_arr_tid = red[r_tarr + 1]
    r_wg_len_id = red[r_tarr + 3]
    r_wgvar = find_op(red, 59)
    while (red[r_wgvar] & 0xFFFF) != 59 or red[r_wgvar + 3] != 4:
        r_wgvar = find_op(red, 59, r_wgvar + (red[r_wgvar] >> 16))
    r_wgvar_id = red[r_wgvar + 2]
    r_lvar = find_op(red, 59, r_fn)
    while (red[r_lvar] & 0xFFFF) != 59 or red[r_lvar + 3] != 7:
        r_lvar = find_op(red, 59, r_lvar + (red[r_lvar] >> 16))
    r_lvar_id = red[r_lvar + 2]
    r_ret = find_op(red, 253)
    r_bar = find_op(red, 224)
    r_sem_c = find_op(red, 43)
    while red[r_sem_c + 3] != 264:
        r_sem_c = find_op(red, 43, r_sem_c + 4)
    r_atom = find_op(red, 234)
    r_bound = red[3]
    red_arr_load = (
        [red[0], red[1], red[2], r_bound + 2, red[4]]
        + red[5 : r_tarr + 4]
        + [(4 << 16) | 28, r_bound, 5, r_c1_id]
        + red[r_tarr + 4 : r_ret]
        + [(4 << 16) | 61, r_bound, r_bound + 1, r_wgvar_id]
        + red[r_ret:]
    )
    red_dup_arr_load = (
        [red[0], red[1], red[2], r_bound + 2, red[4]]
        + red[5 : r_tarr + 4]
        + [(4 << 16) | 28, r_bound, 5, r_wg_len_id]
        + red[r_tarr + 4 : r_ret]
        + [(4 << 16) | 61, r_bound, r_bound + 1, r_wgvar_id]
        + red[r_ret:]
    )
    red_cont_ret = (
        [red[0], red[1], red[2], r_bound + 2, red[4]]
        + red[5:r_cont_br]
        + [
            (3 << 16) | 247, r_bound + 1, 0,
            (4 << 16) | 250, r_hdr_cond, r_bound, r_bound + 1,
            (2 << 16) | 248, r_bound,
            (1 << 16) | 253,
            (2 << 16) | 248, r_bound + 1,
            (2 << 16) | 249, r_hdr_lbl,
        ]
        + red[r_cont_br + 2 :]
    )
    red_sel_arr = (
        [red[0], red[1], red[2], r_bound + 3, red[4]]
        + red[5:r_ret]
        + [
            (5 << 16) | 170, 4, r_bound, r_c1_id, r_c1_id,
            (4 << 16) | 61, r_wg_arr_tid, r_bound + 1, r_wgvar_id,
            (6 << 16) | 169, r_wg_arr_tid, r_bound + 2, r_bound, r_bound + 1, r_bound + 1,
        ]
        + red[r_ret:]
    )
    red_bar_inv = (
        [red[0], red[1], red[2], r_bound + 1, red[4]]
        + red[5:r_fn]
        + [(4 << 16) | 43, 5, r_bound, 4]
        + red[r_fn : r_bar + 2]
        + [r_bound]
        + red[r_bar + 3 :]
    )

    m_sel1 = find_op(mat, 247)
    m_out = mat[m_sel1 + 1]
    m_sel2 = find_op(mat, 247, m_sel1 + 3)
    m_in = mat[m_sel2 + 1]
    m_br_in = find_op(mat, 249, m_sel2)
    while mat[m_br_in + 1] != m_in:
        m_br_in = find_op(mat, 249, m_br_in + 2)

    d_ext = find_op(den, 10)
    d_ext_wc = den[d_ext] >> 16
    man_mdec1 = find_op(mandel, 72)
    while mandel[man_mdec1 + 2] != 1 or mandel[man_mdec1 + 4] != 4:
        man_mdec1 = find_op(mandel, 72, man_mdec1 + 5)
    c_call = find_op(rcp_sq, 57)
    rcp_exec = find_op(rcp_sq, 16)
    rcp_fn1 = find_op(rcp_sq, 54)
    rcp_fn2 = find_op(rcp_sq, 54, rcp_fn1 + 5)
    rcp_fn2_id = rcp_sq[rcp_fn2 + 2]
    r_dec = find_op(red, 71)

    def mk_spv_mod(decs: list[int], types: list[int], fn_body: list[int], mod_bound: int = 20) -> list[int]:
        return [
            0x07230203, 0x00010300, 0, mod_bound, 0,
            (2 << 16) | 17, 1, (3 << 16) | 14, 0, 1, (5 << 16) | 15, 5, 2, 0x6E69616D, 0, (6 << 16) | 16, 2, 17, 1, 1, 1,
            *decs,
            (2 << 16) | 19, 3, (4 << 16) | 21, 5, 32, 0, (3 << 16) | 33, 6, 3,
            *types,
            (5 << 16) | 54, 3, 2, 0, 6, (2 << 16) | 248, 9, *fn_body, (1 << 16) | 253, (1 << 16) | 56,
        ]

    nested_structs_256: list[int] = []
    prev_st = 5
    for sid in range(10, 266):
        nested_structs_256.extend([(3 << 16) | 30, sid, prev_st])
        prev_st = sid

    nested_arrs_256: list[int] = [(4 << 16) | 43, 5, 7, 0, (4 << 16) | 43, 5, 8, 1]
    prev_arr = 5
    for aid in range(10, 266):
        nested_arrs_256.extend([(4 << 16) | 28, aid, prev_arr, 8])
        prev_arr = aid
    nested_arrs_256.extend([(4 << 16) | 32, 266, 4, prev_arr, (4 << 16) | 32, 267, 4, 5, (4 << 16) | 59, 266, 268, 4])

    mutations = [
        ("op_zero", base[: p_iadd + 3] + [0] + base[p_iadd + 4 :]),
        ("op_oob", base[: p_iadd + 4] + [bound] + base[p_iadd + 5 :]),
        ("branch_to_type", base[: p_brc + 2] + [5] + base[p_brc + 3 :]),
        ("unknown_fn_op", base[:p_ret] + [(1 << 16) | 60000] + base[p_ret:]),
        ("zero_localsize", base[: p_exec + 3] + [0] + base[p_exec + 4 :]),
        ("bad_mem_model", base[: p_mem + 1] + [1] + base[p_mem + 2 :]),
        ("global_fn_var", [base[0], base[1], base[2], bound + 1, base[4]] + base[5:p_fn] + [(4 << 16) | 59, 12, bound, 7] + base[p_fn:]),
        ("dup_label", base[:p_ret] + [(2 << 16) | 249, hdr_lbl, (2 << 16) | 248, hdr_lbl] + base[p_ret:]),
        ("zero_exec_target", base[: p_exec + 1] + [0] + base[p_exec + 2 :]),
        ("missing_sel_merge", base[:p_selm] + base[p_selm + 3 :]),
        ("branch_to_entry", base[: p_br + 1] + [hdr_lbl] + base[p_br + 2 :]),
        ("sel_merge_self", base[: p_selm + 1] + [hdr_lbl] + base[p_selm + 2 :]),
        ("br_cond_int", base[: p_brc + 1] + [17] + base[p_brc + 2 :]),
        ("store_non_ptr", base[: p_store + 1] + [iadd_res] + base[p_store + 2 :]),
        ("iadd_ptr_operand", base[: p_iadd + 3] + [13] + base[p_iadd + 4 :]),
        ("iadd_void_res", base[: p_iadd + 1] + [3] + base[p_iadd + 2 :]),
        ("vec5_type", [base[0], base[1], base[2], bound + 1, base[4]] + base[5:p_fn] + [(4 << 16) | 23, bound, 5, 5] + base[p_fn:]),
        ("var_ptr_sc_mismatch", base[: p_var + 3] + [4] + base[p_var + 4 :]),
        ("dup_entry_point", base[: p_ent + ent_wc] + base[p_ent : p_ent + ent_wc] + base[p_ent + ent_wc :]),
        ("load_mismatch_res_ty", base[: p_load + 1] + [7] + base[p_load + 2 :]),
        ("store_readonly_input", base[:p_ret] + [(3 << 16) | 62, ac_ptr, 17] + base[p_ret:]),
        ("undef_ssa_cross_blk", base[:p_ret] + [(3 << 16) | 62, store_ptr, iadd_res] + base[p_ret:]),
        ("dup_local_size", base[:p_exec] + [(6 << 16) | 16, 2, 17, 2, 1, 1] + base[p_exec:]),
        ("self_loop_no_merge", base[: p_br + 1] + [br_blk_lbl] + base[p_br + 2 :]),
        ("loop_no_back_edge", red[: r_cont_br + 1] + [r_merge_lbl] + red[r_cont_br + 2 :]),
        ("local_var_zero_id", base[: p_lbl + 2] + [(4 << 16) | 59, 12, 0, 7] + base[p_lbl + 2 :]),
        ("local_var_dup_id", base[: p_lbl + 2] + [(4 << 16) | 59, 12, 5, 7] + base[p_lbl + 2 :]),
        ("local_var_oob_id", base[: p_lbl + 2] + [(4 << 16) | 59, 12, bound, 7] + base[p_lbl + 2 :]),
        ("load_arr_len_mismatch", red_arr_load),
        ("load_unsized_ssbo_struct", [base[0], base[1], base[2], bound + 1, base[4]] + base[5:p_ret] + [(4 << 16) | 61, ssbo_st_id, bound, ssbo_var_id] + base[p_ret:]),
        ("mdec_oob_member", base[:p_mdec] + [(5 << 16) | 72, ssbo_st_id, 99, 35, 0] + base[p_mdec:]),
        ("unknown_builtin", base[: p_dec_bi + 3] + [9999] + base[p_dec_bi + 4 :]),
        ("missing_entry_iface", base[:p_ent] + [((ent_wc - 1) << 16) | 15] + base[p_ent + 1 : p_ent + ent_wc - 3] + base[p_ent + ent_wc - 2 :]),
        ("bad_barrier_scope", red[: r_bar + 1] + [red[r_bar + 3]] + red[r_bar + 2 :]),
        ("denorm_without_ext", den[:d_ext] + den[d_ext + d_ext_wc :]),
        ("trunc_type_vec", base[:p_tvec] + [(1 << 16) | 23] + base[p_tvec + tvec_wc :]),
        ("fn_call_bad_arg_ty", rcp_sq[: c_call + 4] + [16] + rcp_sq[c_call + 5 :]),
        ("continue_bypass_return", red_cont_ret),
        ("nested_sel_bypass_merge", mat[: m_br_in + 1] + [m_out] + mat[m_br_in + 2 :]),
        ("unreachable_self_loop", [base[0], base[1], base[2], bound + 1, base[4]] + base[5:p_fn_end] + [(2 << 16) | 248, bound, (2 << 16) | 249, bound] + base[p_fn_end:]),
        ("dup_arr_type_load", red_dup_arr_load),
        ("signed_neg_arr_len", [base[0], base[1], base[2], bound + 2, base[4]] + base[5:p_fn] + [(4 << 16) | 43, i32_tid, bound, 0xFFFFFFFF, (4 << 16) | 28, bound + 1, 5, bound] + base[p_fn:]),
        ("select_arr_type", red_sel_arr),
        (
            "select_vec_scalar_cond",
            [base[0], base[1], base[2], bound + 3, base[4]]
            + base[5:p_ret]
            + [(5 << 16) | 170, 4, bound, u32_c0_id, u32_c0_id, (4 << 16) | 61, 8, bound + 1, 13, (6 << 16) | 169, 8, bound + 2, bound, bound + 1, bound + 1]
            + base[p_ret:],
        ),
        (
            "local_var_rtarr",
            [base[0], base[1], base[2], bound + 2, base[4]]
            + base[5:p_fn]
            + [(4 << 16) | 32, bound, 7, rtarr_id]
            + base[p_fn : p_lbl + 2]
            + [(4 << 16) | 59, bound, bound + 1, 7]
            + base[p_lbl + 2 :],
        ),
        ("barrier_invocation_sem", red_bar_inv),
        ("atomic_function_sc", red[: r_atom + 3] + [r_lvar_id] + red[r_atom + 4 :]),
        ("localsize_wrong_fn", rcp_sq[: rcp_exec + 1] + [rcp_fn2_id] + rcp_sq[rcp_exec + 2 :]),
        ("ssbo_missing_block", base[:p_dec_blk] + base[p_dec_blk + 3 :]),
        ("bad_array_stride", base[: p_dec_stride + 3] + [1] + base[p_dec_stride + 4 :]),
        ("bad_ext_import", base[: p_exti + 2] + [0x41414141] + base[p_exti + 3 :]),
        (
            "bad_block_order",
            [base[0], base[1], base[2], bound + 2, base[4]]
            + base[5:p_ret]
            + [(2 << 16) | 249, bound, (2 << 16) | 248, bound + 1, (1 << 16) | 253, (2 << 16) | 248, bound, (2 << 16) | 249, bound + 1]
            + base[p_ret + 1 :],
        ),
        ("bound_over_max", [base[0], base[1], base[2], 0x00400001, base[4]] + base[5:]),
        ("dup_non_agg_type", [base[0], base[1], base[2], bound + 1, base[4]] + base[5:p_fn] + [(2 << 16) | 20, bound] + base[p_fn:]),
        ("dup_block_dec", base[:p_dec_blk] + [(3 << 16) | 71, ssbo_st_id, 2] + base[p_dec_blk:]),
        ("dup_entry_iface", base[:p_ent] + [((ent_wc + 1) << 16) | 15] + base[p_ent + 1 : p_ent + ent_wc] + [13] + base[p_ent + ent_wc :]),
        ("pc_overlap_offsets", mandel[: man_mdec1 + 4] + [0] + mandel[man_mdec1 + 5 :]),
        ("barrier_seq_cst", red[: r_sem_c + 3] + [272] + red[r_sem_c + 4 :]),
        ("barrier_subgroup_mem", red[: r_sem_c + 3] + [136] + red[r_sem_c + 4 :]),
        ("large_dec_enum", base[: p_dec_blk + 2] + [0x80000000] + base[p_dec_blk + 3 :]),
        (
            "arr_vec2_off4",
            [
                0x07230203, 0x00010300, 0, 20, 0,
                (2 << 16) | 17, 1, (3 << 16) | 14, 0, 1, (5 << 16) | 15, 5, 2, 0x6E69616D, 0, (6 << 16) | 16, 2, 17, 1, 1, 1,
                (4 << 16) | 71, 11, 6, 16, (3 << 16) | 71, 12, 2, (5 << 16) | 72, 12, 0, 35, 4,
                (4 << 16) | 71, 14, 34, 0, (4 << 16) | 71, 14, 33, 0,
                (2 << 16) | 19, 3, (4 << 16) | 21, 5, 32, 0, (3 << 16) | 33, 6, 3, (4 << 16) | 43, 5, 8, 1,
                (4 << 16) | 23, 10, 5, 2, (4 << 16) | 28, 11, 10, 8, (3 << 16) | 30, 12, 11,
                (4 << 16) | 32, 13, 12, 12, (4 << 16) | 59, 13, 14, 12,
                (5 << 16) | 54, 3, 2, 0, 6, (2 << 16) | 248, 9, (1 << 16) | 253, (1 << 16) | 56,
            ],
        ),
        (
            "nested_struct_tail_pad",
            [
                0x07230203, 0x00010300, 0, 20, 0,
                (2 << 16) | 17, 1, (3 << 16) | 14, 0, 1, (5 << 16) | 15, 5, 2, 0x6E69616D, 0, (6 << 16) | 16, 2, 17, 1, 1, 1,
                (5 << 16) | 72, 11, 0, 35, 0, (3 << 16) | 71, 12, 2, (5 << 16) | 72, 12, 0, 35, 0, (5 << 16) | 72, 12, 1, 35, 12,
                (4 << 16) | 71, 14, 34, 0, (4 << 16) | 71, 14, 33, 0,
                (2 << 16) | 19, 3, (4 << 16) | 21, 5, 32, 0, (3 << 16) | 33, 6, 3,
                (4 << 16) | 23, 10, 5, 3, (3 << 16) | 30, 11, 10, (4 << 16) | 30, 12, 11, 5,
                (4 << 16) | 32, 13, 12, 12, (4 << 16) | 59, 13, 14, 12,
                (5 << 16) | 54, 3, 2, 0, 6, (2 << 16) | 248, 9, (1 << 16) | 253, (1 << 16) | 56,
            ],
        ),
        (
            "bool_input_var",
            [
                0x07230203, 0x00010300, 0, 20, 0,
                (2 << 16) | 17, 1, (3 << 16) | 14, 0, 1, (5 << 16) | 15, 5, 2, 0x6E69616D, 0, (6 << 16) | 16, 2, 17, 1, 1, 1,
                (2 << 16) | 19, 3, (2 << 16) | 20, 4, (3 << 16) | 33, 6, 3,
                (4 << 16) | 32, 10, 1, 4, (4 << 16) | 59, 10, 11, 1,
                (5 << 16) | 54, 3, 2, 0, 6, (2 << 16) | 248, 9, (1 << 16) | 253, (1 << 16) | 56,
            ],
        ),
        (
            "unused_nested_block",
            [
                0x07230203, 0x00010300, 0, 20, 0,
                (2 << 16) | 17, 1, (3 << 16) | 14, 0, 1, (5 << 16) | 15, 5, 2, 0x6E69616D, 0, (6 << 16) | 16, 2, 17, 1, 1, 1,
                (3 << 16) | 71, 11, 2, (5 << 16) | 72, 11, 0, 35, 0,
                (3 << 16) | 71, 12, 2, (5 << 16) | 72, 12, 0, 35, 0,
                (2 << 16) | 19, 3, (4 << 16) | 21, 5, 32, 0, (3 << 16) | 33, 6, 3,
                (3 << 16) | 30, 11, 5, (3 << 16) | 30, 12, 11,
                (5 << 16) | 54, 3, 2, 0, 6, (2 << 16) | 248, 9, (1 << 16) | 253, (1 << 16) | 56,
            ],
        ),
        ("wg_array_stride", red[:r_dec] + [(4 << 16) | 71, r_wg_arr_tid, 6, 4] + red[r_dec:]),
        (
            "wg_struct_offset",
            mk_spv_mod(
                [(5 << 16) | 72, 11, 0, 35, 0],
                [(3 << 16) | 30, 11, 5, (4 << 16) | 32, 12, 4, 11, (4 << 16) | 59, 12, 13, 4],
                [],
            ),
        ),
        ("localsize_overflow", base[: p_exec + 3] + [65536, 65536, 1] + base[p_exec + 6 :]),
        ("fn_params_256", mk_spv_mod([], [((3 + 256) << 16) | 33, 10, 3] + [5] * 256, [])),
        (
            "ac_indices_256",
            mk_spv_mod([], nested_arrs_256, [((4 + 256) << 16) | 65, 267, 269, 268] + [7] * 256, mod_bound=270),
        ),
        ("struct_depth_256", mk_spv_mod([], nested_structs_256, [], mod_bound=266)),
        ("struct_members_16384", mk_spv_mod([], [((2 + 16384) << 16) | 30, 10] + [5] * 16384, [])),
        (
            "arr_vec3_tail_off28",
            mk_spv_mod(
                [(4 << 16) | 71, 11, 6, 16, (3 << 16) | 71, 12, 2, (5 << 16) | 72, 12, 0, 35, 0, (5 << 16) | 72, 12, 1, 35, 28, (4 << 16) | 71, 14, 34, 0, (4 << 16) | 71, 14, 33, 0],
                [(4 << 16) | 43, 5, 8, 2, (4 << 16) | 23, 10, 5, 3, (4 << 16) | 28, 11, 10, 8, (4 << 16) | 30, 12, 11, 5, (4 << 16) | 32, 13, 12, 12, (4 << 16) | 59, 13, 14, 12],
                [],
            ),
        ),
        (
            "gvars_65536",
            mk_spv_mod(
                [],
                [(4 << 16) | 32, 10, 4, 5] + [w for vid in range(11, 11 + 65536) for w in ((4 << 16) | 59, 10, vid, 4)],
                [],
                mod_bound=65548,
            ),
        ),
        (
            "lvars_524288",
            mk_spv_mod(
                [],
                [(4 << 16) | 32, 10, 7, 5],
                [w for vid in range(11, 11 + 524288) for w in ((4 << 16) | 59, 10, vid, 7)],
                mod_bound=524300,
            ),
        ),
    ]
    mut_tmp = out_dir.parent / "_mut_check.spv"
    for label, mutated in mutations:
        rejected = False
        try:
            validate_spirv_words(mutated, f"mut:{label}")
        except AssertionError:
            rejected = True
        require(rejected, f"Python SPIR-V validator accepted malformed mutation: {label}")
        if spirv_val is not None:
            mut_tmp.write_bytes(struct.pack(f"<{len(mutated)}I", *mutated))
            proc = subprocess.run([spirv_val, "--target-env", "vulkan1.1", str(mut_tmp)], capture_output=True, text=True, timeout=30)
            require(
                proc.returncode == 1 and "error:" in (proc.stderr + proc.stdout).lower(),
                f"external spirv-val did not reject mutation {label} with rc=1/error: rc={proc.returncode} err={proc.stderr.strip()!r}",
            )
    hdr_pfx = [0x07230203, 0x00010300, 0, 20, 0, (2 << 16) | 17, 1, (3 << 16) | 14, 0, 1, (5 << 16) | 15, 5, 2, 0x6E69616D, 0, (6 << 16) | 16, 2, 17, 1, 1, 1, (2 << 16) | 19, 3, (2 << 16) | 20, 4, (4 << 16) | 21, 5, 32, 0, (3 << 16) | 33, 6, 3, (4 << 16) | 43, 5, 7, 0, (4 << 16) | 43, 5, 8, 1, (5 << 16) | 54, 3, 2, 0, 6, (2 << 16) | 248, 9, (5 << 16) | 170, 4, 10, 7, 8]
    pos_cfgs = [
        ("loop_test_body", hdr_pfx + [(2 << 16) | 249, 11, (2 << 16) | 248, 11, (4 << 16) | 246, 14, 13, 0, (2 << 16) | 249, 12, (2 << 16) | 248, 12, (4 << 16) | 250, 10, 13, 14, (2 << 16) | 248, 13, (2 << 16) | 249, 11, (2 << 16) | 248, 14, (1 << 16) | 253, (1 << 16) | 56]),
        ("valid_break", hdr_pfx + [(2 << 16) | 249, 11, (2 << 16) | 248, 11, (4 << 16) | 246, 14, 13, 0, (4 << 16) | 250, 10, 12, 14, (2 << 16) | 248, 12, (3 << 16) | 247, 15, 0, (4 << 16) | 250, 10, 14, 15, (2 << 16) | 248, 15, (2 << 16) | 249, 13, (2 << 16) | 248, 13, (2 << 16) | 249, 11, (2 << 16) | 248, 14, (1 << 16) | 253, (1 << 16) | 56]),
        ("valid_continue", hdr_pfx + [(2 << 16) | 249, 11, (2 << 16) | 248, 11, (4 << 16) | 246, 14, 13, 0, (4 << 16) | 250, 10, 12, 14, (2 << 16) | 248, 12, (3 << 16) | 247, 15, 0, (4 << 16) | 250, 10, 13, 15, (2 << 16) | 248, 15, (2 << 16) | 249, 13, (2 << 16) | 248, 13, (2 << 16) | 249, 11, (2 << 16) | 248, 14, (1 << 16) | 253, (1 << 16) | 56]),
        (
            "arr_tail_scalar_off20",
            mk_spv_mod(
                [(4 << 16) | 71, 11, 6, 16, (3 << 16) | 71, 12, 2, (5 << 16) | 72, 12, 0, 35, 0, (5 << 16) | 72, 12, 1, 35, 20, (4 << 16) | 71, 14, 34, 0, (4 << 16) | 71, 14, 33, 0],
                [(4 << 16) | 43, 5, 8, 2, (4 << 16) | 28, 11, 5, 8, (4 << 16) | 30, 12, 11, 5, (4 << 16) | 32, 13, 12, 12, (4 << 16) | 59, 13, 14, 12],
                [],
            ),
        ),
    ]
    for label, mod_ws in pos_cfgs:
        validate_spirv_words(mod_ws, f"pos:{label}")
        if spirv_val is not None:
            mut_tmp.write_bytes(struct.pack(f"<{len(mod_ws)}I", *mod_ws))
            subprocess.run([spirv_val, "--target-env", "vulkan1.1", str(mut_tmp)], check=True, timeout=30)
    mut_tmp.unlink(missing_ok=True)
    return len(mutations), len(pos_cfgs)


# ---- Reference IEEE-754 F32 / FMA & workload oracles

def f32_bits(x: float) -> int:
    return struct.unpack("<I", struct.pack("<f", x))[0]


def bits_f32(w: int) -> float:
    return struct.unpack("<f", struct.pack("<I", w & 0xFFFFFFFF))[0]


def fraction_to_f32_bits(val: Fraction, sign_hint: int = 0) -> int:
    """Exact IEEE-754 binary32 round-to-nearest-even from an exact rational."""
    if val == 0:
        return 0x80000000 if sign_hint else 0
    sign = 1 if val < 0 else 0
    av = -val if sign else val
    num, den = av.numerator, av.denominator
    k = num.bit_length() - den.bit_length()
    if (num << max(0, -k)) < (den << max(0, k)):
        k -= 1
    if k > 127:
        return (sign << 31) | 0x7F800000
    exp_unb = k if k >= -126 else -126
    shift = 23 - exp_unb
    s_num = (num << shift) if shift >= 0 else num
    s_den = den if shift >= 0 else (den << (-shift))
    q, rem = divmod(s_num, s_den)
    twice_rem = rem * 2
    if twice_rem > s_den or (twice_rem == s_den and (q & 1)):
        q += 1
    if q >= (1 << 24):
        q >>= 1
        exp_unb += 1
    if exp_unb > 127:
        return (sign << 31) | 0x7F800000
    exp_b = 0 if (exp_unb == -126 and q < (1 << 23)) else (exp_unb + 127)
    return (sign << 31) | (exp_b << 23) | (q & 0x7FFFFF)


def exact_fma_bits(a_bits: int, b_bits: int, c_bits: int) -> int:
    fa, fb, fc = bits_f32(a_bits), bits_f32(b_bits), bits_f32(c_bits)
    if math.isnan(fa) or math.isnan(fb) or math.isnan(fc):
        return 0x7FC00000
    if math.isinf(fa) or math.isinf(fb) or math.isinf(fc):
        res = fa * fb + fc
        return 0x7FC00000 if math.isnan(res) else f32_bits(res)
    prod_val = Fraction(fa) * Fraction(fb)
    c_val = Fraction(fc)
    neg_zero = ((a_bits >> 31) ^ (b_bits >> 31)) & (c_bits >> 31)
    return fraction_to_f32_bits(prod_val + c_val, neg_zero)


def exact_rcp_bits(a_bits: int) -> int:
    fa = bits_f32(a_bits)
    if math.isnan(fa):
        return 0x7FC00000
    if fa == 0.0:
        return (a_bits & 0x80000000) | 0x7F800000
    if math.isinf(fa):
        return a_bits & 0x80000000
    return fraction_to_f32_bits(Fraction(1) / Fraction(fa), (a_bits >> 31) & 1)


def exact_sqrt_bits(a_bits: int) -> int:
    fa = bits_f32(a_bits)
    if math.isnan(fa):
        return 0x7FC00000
    if a_bits == 0x80000000 or fa == 0.0:
        return a_bits
    if fa < 0.0:
        return 0x7FC00000
    if math.isinf(fa):
        return 0x7F800000
    # Compute floor/nearest-even IEEE-754 binary32 sqrt directly from exact rational Fraction.
    val = Fraction(fa)
    k = (val.numerator.bit_length() - val.denominator.bit_length()) // 2
    while (val.numerator << max(0, -2 * (k + 1))) >= (val.denominator << max(0, 2 * (k + 1))):
        k += 1
    while (val.numerator << max(0, -2 * k)) < (val.denominator << max(0, 2 * k)):
        k -= 1
    exp_unb = max(k, -126)
    shift = 2 * (23 - exp_unb)
    s_num = (val.numerator << shift) if shift >= 0 else val.numerator
    s_den = val.denominator if shift >= 0 else (val.denominator << (-shift))
    # Compare against (q + 1/2)^2 * s_den <=> 4*s_num vs s_den * (2*q + 1)^2
    q2_num = (4 * s_num) // s_den
    isq = math.isqrt(q2_num)
    if (isq & 1) == 0:
        q = isq // 2
    else:
        q = isq // 2
        half_sq = s_den * ((2 * q + 1) ** 2)
        if 4 * s_num > half_sq or (4 * s_num == half_sq and (q & 1)):
            q += 1
    if q >= (1 << 24):
        q >>= 1
        exp_unb += 1
    exp_b = 0 if (exp_unb == -126 and q < (1 << 23)) else (exp_unb + 127)
    return (exp_b << 23) | (q & 0x7FFFFF)


def ulp_diff(a_bits: int, b_bits: int) -> int:
    def to_ord(w: int) -> int:
        s = (w >> 31) & 1
        m = w & 0x7FFFFFFF
        return -m if s else m
    return abs(to_ord(a_bits) - to_ord(b_bits))


def s32(w: int) -> int:
    w &= 0xFFFFFFFF
    return w - 0x100000000 if (w & 0x80000000) else w


# ---- Vulkan compute runner

def vk_check(res: int, label: str) -> None:
    if res != VK_SUCCESS:
        raise RuntimeError(f"{label} failed with VkResult={res}")


class VulkanRunner:
    """Minimal Vulkan 1.1 compute runner using libvulkan.so.1 via ctypes."""

    def __init__(self, target_kind: str):
        self.lib = ctypes.CDLL("libvulkan.so.1")
        self._bind_fns()
        self.instance = ctypes.c_void_p()
        self.device = ctypes.c_void_p()
        self.cmd_pool = 0
        self.desc_pool = 0
        self.has_float_controls = False
        self.denorm_preserve_f32 = False

        app = VkApplicationInfo(
            sType=VK_STRUCTURE_TYPE_APPLICATION_INFO,
            pNext=None,
            pApplicationName=b"disp-gpu-test",
            applicationVersion=1,
            pEngineName=b"disp",
            engineVersion=1,
            apiVersion=VK_API_VERSION_1_1,
        )
        ici = VkInstanceCreateInfo(
            sType=VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO,
            pNext=None,
            flags=0,
            pApplicationInfo=ctypes.pointer(app),
            enabledLayerCount=0,
            ppEnabledLayerNames=None,
            enabledExtensionCount=0,
            ppEnabledExtensionNames=None,
        )
        rc = self.lib.vkCreateInstance(ctypes.byref(ici), None, ctypes.byref(self.instance))
        if rc in (VK_ERROR_INITIALIZATION_FAILED, VK_ERROR_INCOMPATIBLE_DRIVER):
            raise VulkanDeviceUnavailableError(f"vkCreateInstance unavailable (VkResult={rc})")
        vk_check(rc, "vkCreateInstance")
        try:
            count = ctypes.c_uint32(0)
            rc = self.lib.vkEnumeratePhysicalDevices(self.instance, ctypes.byref(count), None)
            if rc == VK_ERROR_INITIALIZATION_FAILED or (rc == VK_SUCCESS and count.value == 0):
                raise VulkanDeviceUnavailableError("No Vulkan physical devices available")
            vk_check(rc, "enumPhysCount")
            devs = (ctypes.c_void_p * count.value)()
            rc = self.lib.vkEnumeratePhysicalDevices(self.instance, ctypes.byref(count), devs)
            if rc == VK_ERROR_INITIALIZATION_FAILED or (rc == VK_SUCCESS and count.value == 0):
                raise VulkanDeviceUnavailableError("No Vulkan physical devices available")
            vk_check(rc, "enumPhys")

            chosen = None
            chosen_name = ""
            want_type = VK_PHYSICAL_DEVICE_TYPE_CPU if target_kind == "cpu" else VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU
            for d in devs:
                props = VkPhysicalDevicePropertiesBuf()
                self.lib.vkGetPhysicalDeviceProperties(d, ctypes.byref(props))
                if props.deviceType != want_type:
                    continue
                name = props.deviceName.decode("utf-8", "replace")
                lname = name.lower()
                ecnt = ctypes.c_uint32(0)
                vk_check(self.lib.vkEnumerateDeviceExtensionProperties(d, None, ctypes.byref(ecnt), None), "enumCandExtCount")
                exts = (VkExtensionProperties * max(1, ecnt.value))()
                if ecnt.value:
                    vk_check(self.lib.vkEnumerateDeviceExtensionProperties(d, None, ctypes.byref(ecnt), exts), "enumCandExt")
                ext_names_set = {e.extensionName for e in exts[: ecnt.value]}
                has_drv_props = (props.apiVersion >= VK_API_VERSION_1_2) or (b"VK_KHR_driver_properties" in ext_names_set)
                drv_ok = False
                if has_drv_props:
                    dp = VkPhysicalDeviceDriverProperties(
                        sType=VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DRIVER_PROPERTIES,
                        pNext=None,
                    )
                    p2_drv = VkPhysicalDeviceProperties2(
                        sType=VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2,
                        pNext=ctypes.addressof(dp),
                    )
                    self.lib.vkGetPhysicalDeviceProperties2(d, ctypes.byref(p2_drv))
                    if target_kind == "cpu":
                        drv_ok = dp.driverID == VK_DRIVER_ID_MESA_LLVMPIPE
                    else:
                        drv_ok = dp.driverID == VK_DRIVER_ID_MESA_RADV and props.vendorID == 0x1002
                elif target_kind == "cpu":
                    drv_ok = ("llvmpipe" in lname) or ("lavapipe" in lname)
                else:
                    drv_ok = (props.vendorID == 0x1002) and ("radv" in lname)
                if drv_ok:
                    chosen, chosen_name = d, name
                    self.has_float_controls = b"VK_KHR_shader_float_controls" in ext_names_set
                    break
            if chosen is None:
                raise VulkanDeviceUnavailableError(f"No verified Vulkan {target_kind} driver/device found")
            self.phys = chosen
            self.device_name = chosen_name

            fc_props = VkPhysicalDeviceFloatControlsProperties(
                sType=VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FLOAT_CONTROLS_PROPERTIES,
                pNext=None,
            )
            p2 = VkPhysicalDeviceProperties2(
                sType=VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2,
                pNext=ctypes.addressof(fc_props) if self.has_float_controls else None,
            )
            self.lib.vkGetPhysicalDeviceProperties2(self.phys, ctypes.byref(p2))
            self.denorm_preserve_f32 = bool(self.has_float_controls and fc_props.shaderDenormPreserveFloat32)

            qcount = ctypes.c_uint32(0)
            self.lib.vkGetPhysicalDeviceQueueFamilyProperties(self.phys, ctypes.byref(qcount), None)
            qprops = (VkQueueFamilyProperties * qcount.value)()
            self.lib.vkGetPhysicalDeviceQueueFamilyProperties(self.phys, ctypes.byref(qcount), qprops)
            self.q_family = next(
                (idx for idx, qp in enumerate(qprops) if qp.queueFlags & VK_QUEUE_COMPUTE_BIT),
                None,
            )
            if self.q_family is None:
                raise RuntimeError(f"{chosen_name}: no compute queue family")

            supp = (ctypes.c_uint32 * 64)()
            self.lib.vkGetPhysicalDeviceFeatures(self.phys, supp)
            if supp[0] == 0:
                raise RuntimeError(f"{chosen_name}: robustBufferAccess not supported")
            enabled_feats = (ctypes.c_uint32 * 64)()
            enabled_feats[0] = 1  # robustBufferAccess = VK_TRUE

            prio = ctypes.c_float(1.0)
            qci = VkDeviceQueueCreateInfo(
                sType=VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO,
                pNext=None,
                flags=0,
                queueFamilyIndex=self.q_family,
                queueCount=1,
                pQueuePriorities=ctypes.pointer(prio),
            )
            ext_names = (ctypes.c_char_p * 1)(b"VK_KHR_shader_float_controls")
            dci = VkDeviceCreateInfo(
                sType=VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO,
                pNext=None,
                flags=0,
                queueCreateInfoCount=1,
                pQueueCreateInfos=ctypes.pointer(qci),
                enabledLayerCount=0,
                ppEnabledLayerNames=None,
                enabledExtensionCount=1 if self.has_float_controls else 0,
                ppEnabledExtensionNames=ctypes.cast(ext_names, ctypes.c_void_p) if self.has_float_controls else None,
                pEnabledFeatures=ctypes.cast(ctypes.pointer(enabled_feats), ctypes.c_void_p),
            )
            vk_check(self.lib.vkCreateDevice(self.phys, ctypes.byref(dci), None, ctypes.byref(self.device)), "vkCreateDevice")
            self.queue = ctypes.c_void_p()
            self.lib.vkGetDeviceQueue(self.device, self.q_family, 0, ctypes.byref(self.queue))

            cpci = VkCommandPoolCreateInfo(
                sType=VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO,
                pNext=None,
                flags=VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT,
                queueFamilyIndex=self.q_family,
            )
            cp = ctypes.c_uint64(0)
            vk_check(self.lib.vkCreateCommandPool(self.device, ctypes.byref(cpci), None, ctypes.byref(cp)), "vkCreateCommandPool")
            self.cmd_pool = cp.value

            psz = VkDescriptorPoolSize(type=VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, descriptorCount=64)
            dpci = VkDescriptorPoolCreateInfo(
                sType=VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO,
                pNext=None,
                flags=0,
                maxSets=16,
                poolSizeCount=1,
                pPoolSizes=ctypes.pointer(psz),
            )
            dp = ctypes.c_uint64(0)
            vk_check(self.lib.vkCreateDescriptorPool(self.device, ctypes.byref(dpci), None, ctypes.byref(dp)), "vkCreateDescriptorPool")
            self.desc_pool = dp.value
        except Exception:
            self.close()
            raise

    def _bind_fns(self) -> None:
        c_v, c_u32, c_u64, c_i32 = ctypes.c_void_p, ctypes.c_uint32, ctypes.c_uint64, ctypes.c_int32
        p_u32, p_u64, p_v = ctypes.POINTER(c_u32), ctypes.POINTER(c_u64), ctypes.POINTER(c_v)
        sigs = [
            ("vkCreateInstance", c_i32, [c_v, c_v, p_v]),
            ("vkDestroyInstance", None, [c_v, c_v]),
            ("vkEnumeratePhysicalDevices", c_i32, [c_v, p_u32, p_v]),
            ("vkGetPhysicalDeviceProperties", None, [c_v, c_v]),
            ("vkGetPhysicalDeviceProperties2", None, [c_v, c_v]),
            ("vkEnumerateDeviceExtensionProperties", c_i32, [c_v, ctypes.c_char_p, p_u32, c_v]),
            ("vkGetPhysicalDeviceMemoryProperties", None, [c_v, c_v]),
            ("vkGetPhysicalDeviceFeatures", None, [c_v, c_v]),
            ("vkGetPhysicalDeviceQueueFamilyProperties", None, [c_v, p_u32, c_v]),
            ("vkCreateDevice", c_i32, [c_v, c_v, c_v, p_v]),
            ("vkDestroyDevice", None, [c_v, c_v]),
            ("vkDeviceWaitIdle", c_i32, [c_v]),
            ("vkGetDeviceQueue", None, [c_v, c_u32, c_u32, p_v]),
            ("vkCreateBuffer", c_i32, [c_v, c_v, c_v, p_u64]),
            ("vkDestroyBuffer", None, [c_v, c_u64, c_v]),
            ("vkGetBufferMemoryRequirements", None, [c_v, c_u64, c_v]),
            ("vkAllocateMemory", c_i32, [c_v, c_v, c_v, p_u64]),
            ("vkFreeMemory", None, [c_v, c_u64, c_v]),
            ("vkBindBufferMemory", c_i32, [c_v, c_u64, c_u64, c_u64]),
            ("vkMapMemory", c_i32, [c_v, c_u64, c_u64, c_u64, c_u32, p_v]),
            ("vkUnmapMemory", None, [c_v, c_u64]),
            ("vkCreateShaderModule", c_i32, [c_v, c_v, c_v, p_u64]),
            ("vkDestroyShaderModule", None, [c_v, c_u64, c_v]),
            ("vkCreateDescriptorSetLayout", c_i32, [c_v, c_v, c_v, p_u64]),
            ("vkDestroyDescriptorSetLayout", None, [c_v, c_u64, c_v]),
            ("vkCreatePipelineLayout", c_i32, [c_v, c_v, c_v, p_u64]),
            ("vkDestroyPipelineLayout", None, [c_v, c_u64, c_v]),
            ("vkCreateComputePipelines", c_i32, [c_v, c_u64, c_u32, c_v, c_v, p_u64]),
            ("vkDestroyPipeline", None, [c_v, c_u64, c_v]),
            ("vkCreateDescriptorPool", c_i32, [c_v, c_v, c_v, p_u64]),
            ("vkDestroyDescriptorPool", None, [c_v, c_u64, c_v]),
            ("vkAllocateDescriptorSets", c_i32, [c_v, c_v, p_u64]),
            ("vkUpdateDescriptorSets", None, [c_v, c_u32, c_v, c_u32, c_v]),
            ("vkCreateCommandPool", c_i32, [c_v, c_v, c_v, p_u64]),
            ("vkDestroyCommandPool", None, [c_v, c_u64, c_v]),
            ("vkAllocateCommandBuffers", c_i32, [c_v, c_v, p_v]),
            ("vkBeginCommandBuffer", c_i32, [c_v, c_v]),
            ("vkEndCommandBuffer", c_i32, [c_v]),
            ("vkCmdBindPipeline", None, [c_v, c_u32, c_u64]),
            ("vkCmdBindDescriptorSets", None, [c_v, c_u32, c_u64, c_u32, c_u32, p_u64, c_u32, p_u32]),
            ("vkCmdPushConstants", None, [c_v, c_u64, c_u32, c_u32, c_u32, c_v]),
            ("vkCmdDispatch", None, [c_v, c_u32, c_u32, c_u32]),
            ("vkCmdPipelineBarrier", None, [c_v, c_u32, c_u32, c_u32, c_u32, c_v, c_u32, c_v, c_u32, c_v]),
            ("vkQueueSubmit", c_i32, [c_v, c_u32, c_v, c_u64]),
            ("vkCreateFence", c_i32, [c_v, c_v, c_v, p_u64]),
            ("vkDestroyFence", None, [c_v, c_u64, c_v]),
            ("vkWaitForFences", c_i32, [c_v, c_u32, p_u64, c_u32, c_u64]),
        ]
        for name, res_t, arg_ts in sigs:
            fn = getattr(self.lib, name)
            fn.restype = res_t
            fn.argtypes = arg_ts

    def close(self) -> None:
        if self.device:
            if self.desc_pool:
                self.lib.vkDestroyDescriptorPool(self.device, self.desc_pool, None)
            if self.cmd_pool:
                self.lib.vkDestroyCommandPool(self.device, self.cmd_pool, None)
            self.lib.vkDestroyDevice(self.device, None)
        if self.instance:
            self.lib.vkDestroyInstance(self.instance, None)
        self.device = ctypes.c_void_p()
        self.instance = ctypes.c_void_p()

    def _find_mem_type(self, type_bits: int, flags: int) -> int:
        mp = VkPhysicalDeviceMemoryPropertiesBuf()
        self.lib.vkGetPhysicalDeviceMemoryProperties(self.phys, ctypes.byref(mp))
        for i in range(mp.memoryTypeCount):
            if (type_bits & (1 << i)) and ((mp.memoryTypes[i].propertyFlags & flags) == flags):
                return i
        raise RuntimeError(f"No memory type matching bits={type_bits:#x} flags={flags:#x}")

    def _alloc_buffer(self, words: list[int]) -> tuple[int, int, int]:
        nbytes = max(4, len(words) * 4)
        bci = VkBufferCreateInfo(
            sType=VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO,
            pNext=None,
            flags=0,
            size=nbytes,
            usage=VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
            sharingMode=0,
            queueFamilyIndexCount=0,
            pQueueFamilyIndices=None,
        )
        buf = ctypes.c_uint64(0)
        mem = ctypes.c_uint64(0)
        mapped = False
        try:
            vk_check(self.lib.vkCreateBuffer(self.device, ctypes.byref(bci), None, ctypes.byref(buf)), "vkCreateBuffer")
            req = VkMemoryRequirements()
            self.lib.vkGetBufferMemoryRequirements(self.device, buf.value, ctypes.byref(req))
            midx = self._find_mem_type(req.memoryTypeBits, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT)
            mai = VkMemoryAllocateInfo(
                sType=VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO,
                pNext=None,
                allocationSize=req.size,
                memoryTypeIndex=midx,
            )
            vk_check(self.lib.vkAllocateMemory(self.device, ctypes.byref(mai), None, ctypes.byref(mem)), "vkAllocateMemory")
            vk_check(self.lib.vkBindBufferMemory(self.device, buf.value, mem.value, 0), "vkBindBufferMemory")
            ptr = ctypes.c_void_p()
            vk_check(self.lib.vkMapMemory(self.device, mem.value, 0, VK_WHOLE_SIZE, 0, ctypes.byref(ptr)), "vkMapMemory")
            mapped = True
            arr = (ctypes.c_uint32 * len(words))(*(w & 0xFFFFFFFF for w in words))
            ctypes.memmove(ptr.value, arr, len(words) * 4)
            self.lib.vkUnmapMemory(self.device, mem.value)
            mapped = False
            return buf.value, mem.value, nbytes
        except Exception:
            if mapped and mem.value:
                self.lib.vkUnmapMemory(self.device, mem.value)
            if buf.value:
                self.lib.vkDestroyBuffer(self.device, buf.value, None)
            if mem.value:
                self.lib.vkFreeMemory(self.device, mem.value, None)
            raise

    def _read_buffer(self, mem: int, count: int) -> list[int]:
        ptr = ctypes.c_void_p()
        vk_check(self.lib.vkMapMemory(self.device, mem, 0, VK_WHOLE_SIZE, 0, ctypes.byref(ptr)), "vkMapMemory")
        out = [0] * count
        raw = (ctypes.c_uint32 * count).from_address(ptr.value)
        out[:] = [int(raw[i]) for i in range(count)]
        self.lib.vkUnmapMemory(self.device, mem)
        return out

    def run_stages(self, stages: list[dict], shared_buffers: list[list[int]]) -> list[list[int]]:
        """Execute one or more compute stages on allocated storage buffers with a compute barrier between stages."""
        allocs: list[tuple[int, int, int]] = []
        shaders: list[int] = []
        dsls: list[int] = []
        plays: list[int] = []
        pipes: list[int] = []
        fence = 0
        submitted = False
        wait_ok = False
        try:
            for words in shared_buffers:
                allocs.append(self._alloc_buffer(words))

            cbai = VkCommandBufferAllocateInfo(
                sType=VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO,
                pNext=None,
                commandPool=self.cmd_pool,
                level=0,
                commandBufferCount=1,
            )
            cb = ctypes.c_void_p()
            vk_check(self.lib.vkAllocateCommandBuffers(self.device, ctypes.byref(cbai), ctypes.byref(cb)), "allocCmd")
            cbbi = VkCommandBufferBeginInfo(
                sType=VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO,
                pNext=None,
                flags=VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT,
                pInheritanceInfo=None,
            )
            vk_check(self.lib.vkBeginCommandBuffer(cb, ctypes.byref(cbbi)), "beginCmd")

            for idx, st in enumerate(stages):
                spv_bytes = st["spv_path"].read_bytes()
                spv_words = (ctypes.c_uint32 * (len(spv_bytes) // 4)).from_buffer_copy(spv_bytes)
                smci = VkShaderModuleCreateInfo(
                    sType=VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
                    pNext=None,
                    flags=0,
                    codeSize=len(spv_bytes),
                    pCode=spv_words,
                )
                sm = ctypes.c_uint64(0)
                vk_check(self.lib.vkCreateShaderModule(self.device, ctypes.byref(smci), None, ctypes.byref(sm)), "createShader")
                shaders.append(sm.value)

                buf_indices = st["bindings"]
                binds = (VkDescriptorSetLayoutBinding * len(buf_indices))(
                    *[
                        VkDescriptorSetLayoutBinding(
                            binding=b_slot,
                            descriptorType=VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
                            descriptorCount=1,
                            stageFlags=VK_SHADER_STAGE_COMPUTE_BIT,
                            pImmutableSamplers=None,
                        )
                        for b_slot in range(len(buf_indices))
                    ]
                )
                dslci = VkDescriptorSetLayoutCreateInfo(
                    sType=VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO,
                    pNext=None,
                    flags=0,
                    bindingCount=len(buf_indices),
                    pBindings=binds,
                )
                dsl = ctypes.c_uint64(0)
                vk_check(self.lib.vkCreateDescriptorSetLayout(self.device, ctypes.byref(dslci), None, ctypes.byref(dsl)), "createDSL")
                dsls.append(dsl.value)

                pc_vals = st["scalars"]
                pc_range = VkPushConstantRange(
                    stageFlags=VK_SHADER_STAGE_COMPUTE_BIT,
                    offset=0,
                    size=len(pc_vals) * 4,
                )
                dsl_arr = ctypes.c_uint64(dsl.value)
                plci = VkPipelineLayoutCreateInfo(
                    sType=VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO,
                    pNext=None,
                    flags=0,
                    setLayoutCount=1,
                    pSetLayouts=ctypes.pointer(dsl_arr),
                    pushConstantRangeCount=1 if pc_vals else 0,
                    pPushConstantRanges=ctypes.pointer(pc_range) if pc_vals else None,
                )
                pl = ctypes.c_uint64(0)
                vk_check(self.lib.vkCreatePipelineLayout(self.device, ctypes.byref(plci), None, ctypes.byref(pl)), "createPL")
                plays.append(pl.value)

                cpci = VkComputePipelineCreateInfo(
                    sType=VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO,
                    pNext=None,
                    flags=0,
                    stage=VkPipelineShaderStageCreateInfo(
                        sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,
                        pNext=None,
                        flags=0,
                        stage=VK_SHADER_STAGE_COMPUTE_BIT,
                        module=sm.value,
                        pName=b"main",
                        pSpecializationInfo=None,
                    ),
                    layout=pl.value,
                    basePipelineHandle=0,
                    basePipelineIndex=-1,
                )
                pipe = ctypes.c_uint64(0)
                vk_check(self.lib.vkCreateComputePipelines(self.device, 0, 1, ctypes.byref(cpci), None, ctypes.byref(pipe)), "createPipe")
                pipes.append(pipe.value)

                ds_dsl_arr = ctypes.c_uint64(dsl.value)
                dsai = VkDescriptorSetAllocateInfo(
                    sType=VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO,
                    pNext=None,
                    descriptorPool=self.desc_pool,
                    descriptorSetCount=1,
                    pSetLayouts=ctypes.pointer(ds_dsl_arr),
                )
                dset = ctypes.c_uint64(0)
                vk_check(self.lib.vkAllocateDescriptorSets(self.device, ctypes.byref(dsai), ctypes.byref(dset)), "allocDSet")
                binfos = [VkDescriptorBufferInfo(buffer=allocs[bi][0], offset=0, range=VK_WHOLE_SIZE) for bi in buf_indices]
                writes = (VkWriteDescriptorSet * len(buf_indices))(
                    *[
                        VkWriteDescriptorSet(
                            sType=VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET,
                            pNext=None,
                            dstSet=dset.value,
                            dstBinding=b_slot,
                            dstArrayElement=0,
                            descriptorCount=1,
                            descriptorType=VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
                            pImageInfo=None,
                            pBufferInfo=ctypes.pointer(binfos[b_slot]),
                            pTexelBufferView=None,
                        )
                        for b_slot in range(len(buf_indices))
                    ]
                )
                self.lib.vkUpdateDescriptorSets(self.device, len(buf_indices), writes, 0, None)

                if idx > 0:
                    mb = VkMemoryBarrier(
                        sType=VK_STRUCTURE_TYPE_MEMORY_BARRIER,
                        pNext=None,
                        srcAccessMask=VK_ACCESS_SHADER_WRITE_BIT,
                        dstAccessMask=VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT,
                    )
                    self.lib.vkCmdPipelineBarrier(
                        cb,
                        VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                        VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                        0,
                        1,
                        ctypes.byref(mb),
                        0,
                        None,
                        0,
                        None,
                    )

                self.lib.vkCmdBindPipeline(cb, VK_PIPELINE_BIND_POINT_COMPUTE, pipe.value)
                self.lib.vkCmdBindDescriptorSets(
                    cb, VK_PIPELINE_BIND_POINT_COMPUTE, pl.value, 0, 1, ctypes.byref(ctypes.c_uint64(dset.value)), 0, None
                )
                if pc_vals:
                    pc_arr = (ctypes.c_uint32 * len(pc_vals))(*(v & 0xFFFFFFFF for v in pc_vals))
                    self.lib.vkCmdPushConstants(cb, pl.value, VK_SHADER_STAGE_COMPUTE_BIT, 0, len(pc_vals) * 4, pc_arr)
                gx, gy, gz = st["dispatch"]
                self.lib.vkCmdDispatch(cb, gx, gy, gz)

            host_mb = VkMemoryBarrier(
                sType=VK_STRUCTURE_TYPE_MEMORY_BARRIER,
                pNext=None,
                srcAccessMask=VK_ACCESS_SHADER_WRITE_BIT,
                dstAccessMask=VK_ACCESS_HOST_READ_BIT,
            )
            self.lib.vkCmdPipelineBarrier(
                cb,
                VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                VK_PIPELINE_STAGE_HOST_BIT,
                0,
                1,
                ctypes.byref(host_mb),
                0,
                None,
                0,
                None,
            )
            vk_check(self.lib.vkEndCommandBuffer(cb), "endCmd")

            fci = VkFenceCreateInfo(sType=VK_STRUCTURE_TYPE_FENCE_CREATE_INFO, pNext=None, flags=0)
            f_handle = ctypes.c_uint64(0)
            vk_check(self.lib.vkCreateFence(self.device, ctypes.byref(fci), None, ctypes.byref(f_handle)), "createFence")
            fence = f_handle.value

            si = VkSubmitInfo(
                sType=VK_STRUCTURE_TYPE_SUBMIT_INFO,
                pNext=None,
                waitSemaphoreCount=0,
                pWaitSemaphores=None,
                pWaitDstStageMask=None,
                commandBufferCount=1,
                pCommandBuffers=ctypes.pointer(cb),
                signalSemaphoreCount=0,
                pSignalSemaphores=None,
            )
            vk_check(self.lib.vkQueueSubmit(self.queue, 1, ctypes.byref(si), fence), "vkQueueSubmit")
            submitted = True
            vk_check(self.lib.vkWaitForFences(self.device, 1, ctypes.byref(ctypes.c_uint64(fence)), 1, 5_000_000_000), "vkWaitForFences")
            wait_ok = True

            return [self._read_buffer(mem, len(words)) for (_buf, mem, _nb), words in zip(allocs, shared_buffers)]
        finally:
            if submitted and not wait_ok and self.device:
                self.lib.vkDeviceWaitIdle(self.device)
            if fence:
                self.lib.vkDestroyFence(self.device, fence, None)
            for p in pipes:
                self.lib.vkDestroyPipeline(self.device, p, None)
            for pl in plays:
                self.lib.vkDestroyPipelineLayout(self.device, pl, None)
            for dsl in dsls:
                self.lib.vkDestroyDescriptorSetLayout(self.device, dsl, None)
            for sm in shaders:
                self.lib.vkDestroyShaderModule(self.device, sm, None)
            for buf, mem, _ in allocs:
                self.lib.vkDestroyBuffer(self.device, buf, None)
                self.lib.vkFreeMemory(self.device, mem, None)


# ---- Workload suite & Python reference verification

def exercise_vulkan(out_dir: Path, kind: str) -> dict[str, list[int]]:
    runner = VulkanRunner(kind)
    results: dict[str, list[int]] = {}
    try:
        print(f"vulkan[{kind}]: {runner.device_name} (robustBufferAccess=1)", flush=True)

        # 1. vadd (N = 1000, wg_x = 64, 1024-word buffer with tail sentinel check)
        a = [(i * 2654435761 + 17) & 0xFFFFFFFF for i in range(1000)]
        b = [(i * 1597334677 + 31) & 0xFFFFFFFF for i in range(1000)]
        out_init = [0xDEADBEEF] * 1024
        res = runner.run_stages(
            [{"spv_path": out_dir / "vadd.spv", "bindings": [0, 1, 2], "scalars": [1000], "dispatch": (16, 1, 1)}],
            [a, b, out_init],
        )[2]
        expected_vadd = [(a[i] + b[i]) & 0xFFFFFFFF for i in range(1000)] + [0xDEADBEEF] * 24
        require(res == expected_vadd, f"{kind}: vadd mismatch")
        results["vadd"] = res

        # 2. vadd_small (N = 33, wg_x = 16, tail sentinel check)
        sa = [(i * 13 + 7) & 0xFFFFFFFF for i in range(33)]
        sb = [(i * 29 + 5) & 0xFFFFFFFF for i in range(33)]
        sout = [0xCAFEBABE] * 48
        res = runner.run_stages(
            [{"spv_path": out_dir / "vadd_small.spv", "bindings": [0, 1, 2], "scalars": [33], "dispatch": (3, 1, 1)}],
            [sa, sb, sout],
        )[2]
        expected_small = [(sa[i] + sb[i]) & 0xFFFFFFFF for i in range(33)] + [0xCAFEBABE] * 15
        require(res == expected_small, f"{kind}: vadd_small mismatch")
        results["vadd_small"] = res

        # 3. saxpy (N = 1024 F32 FMA; index 1 holds single-rounding cancellation canary fma(2.25, 1+2^-23, -2.25))
        alpha = f32_bits(2.25)
        sx = [0x3F800001] + [f32_bits(-0.5 + (i % 17) * 0.125) for i in range(1, 1024)]
        sy = [0xBF800002] + [f32_bits(1.25 - (i % 13) * 0.25) for i in range(1, 1024)]
        sx[1] = 0x3F800001
        sy[1] = f32_bits(-2.25)
        res = runner.run_stages(
            [{"spv_path": out_dir / "saxpy.spv", "bindings": [0, 1], "scalars": [1024, alpha], "dispatch": (16, 1, 1)}],
            [sx, sy],
        )[1]
        expected_saxpy = [exact_fma_bits(alpha, sx[i], sy[i]) for i in range(1024)]
        require(res == expected_saxpy, f"{kind}: saxpy FMA mismatch")
        results["saxpy"] = res

        # 4. diverge (N = 256 signed/unsigned/Select/shift mix)
        dx = [
            0, 100, 101, 0xFFFFFFFF, 0xFFFFFFF8, 0x80000000, 0x7FFFFFFF, 42,
        ] + [((i * 0x9E3779B1) ^ (0x80000000 if (i % 3 == 0) else 0)) & 0xFFFFFFFF for i in range(8, 256)]
        res = runner.run_stages(
            [{"spv_path": out_dir / "diverge.spv", "bindings": [0, 1], "scalars": [256], "dispatch": (4, 1, 1)}],
            [dx, [0] * 256],
        )[1]
        expected_div = []
        for idx, v in enumerate(dx):
            lid = idx % 64
            if s32(v) < 0:
                if (lid & 1) == 0:
                    expected_div.append((s32(v) >> 2) & 0xFFFFFFFF)
                else:
                    expected_div.append(((v ^ 0xA5A5A5A5) + 17) & 0xFFFFFFFF)
            else:
                r = (((v << 3) & 0xFFFFFFFF) | (v >> 29)) & 0xFFFFFFFF
                expected_div.append((r + (1 if v > 100 else 0)) & 0xFFFFFFFF)
        require(res == expected_div, f"{kind}: diverge mismatch")
        results["diverge"] = res

        # 5. reduce (N = 250 non-multiple of 64, LDS + Barrier + AtomicAdd)
        rx = [(i * 17 + 3) for i in range(250)]
        res = runner.run_stages(
            [{"spv_path": out_dir / "reduce.spv", "bindings": [0, 1], "scalars": [250], "dispatch": (4, 1, 1)}],
            [rx, [0]],
        )[1]
        require(res == [sum(rx) & 0xFFFFFFFF], f"{kind}: reduce mismatch got={res} expected={sum(rx) & 0xFFFFFFFF}")
        results["reduce"] = res

        # 6. matmul (32x32 2D F32 FMA)
        n = 32
        ma = [f32_bits(((r % 7) - 3) * 0.25 + (k % 5) * 0.125) for r in range(n) for k in range(n)]
        mb = [f32_bits(((k % 5) - 2) * 0.5 + (c % 3) * 0.25) for k in range(n) for c in range(n)]
        res = runner.run_stages(
            [{"spv_path": out_dir / "matmul.spv", "bindings": [0, 1, 2], "scalars": [n], "dispatch": (4, 4, 1)}],
            [ma, mb, [0] * (n * n)],
        )[2]
        expected_mm = []
        for r in range(n):
            for c in range(n):
                acc = 0
                for k in range(n):
                    acc = exact_fma_bits(ma[r * n + k], mb[k * n + c], acc)
                expected_mm.append(acc)
        require(res == expected_mm, f"{kind}: matmul mismatch")
        results["matmul"] = res

        # 7. mandelbrot (64x64 2D divergent While)
        def f32_add(x: float, y: float) -> float:
            return bits_f32(f32_bits(x + y))

        def f32_sub(x: float, y: float) -> float:
            return bits_f32(f32_bits(x - y))

        def f32_mul(x: float, y: float) -> float:
            return bits_f32(f32_bits(x * y))

        w, max_iter = 64, 64
        res = runner.run_stages(
            [{"spv_path": out_dir / "mandelbrot.spv", "bindings": [0], "scalars": [w, max_iter], "dispatch": (8, 8, 1)}],
            [[0] * (w * w)],
        )[0]
        c2 = bits_f32(f32_bits(2.0))
        scale = bits_f32(f32_bits(0.046875))
        c4 = bits_f32(f32_bits(4.0))
        oracle_m = []
        for py in range(w):
            cy = f32_sub(f32_mul(float(py), scale), 1.5)
            for px in range(w):
                cx = f32_sub(f32_mul(float(px), scale), 2.0)
                zx, zy, it = 0.0, 0.0, 0
                while it < max_iter:
                    zx2 = f32_mul(zx, zx)
                    zy2 = f32_mul(zy, zy)
                    nzx = f32_add(f32_sub(zx2, zy2), cx)
                    nzy = f32_add(f32_mul(c2, f32_mul(zx, zy)), cy)
                    zx, zy = nzx, nzy
                    it += 1
                    mag = f32_add(f32_mul(zx, zx), f32_mul(zy, zy))
                    if it < max_iter and not (mag < c4):
                        break
                oracle_m.append(it)
        mismatches = sum(1 for a0, b0 in zip(res, oracle_m) if a0 != b0)
        require(mismatches == 0, f"{kind}: mandelbrot had {mismatches} mismatches vs F32 oracle")
        require(res[32 * w + 32] == max_iter and res[0] == 1, f"{kind}: mandelbrot center/corner wrong")
        results["mandelbrot"] = res

        # 8. Two-stage GPU pipeline (pipeline_s0 -> barrier -> pipeline_s1)
        pin = list(range(256))
        out_pipe = runner.run_stages(
            [
                {"spv_path": out_dir / "pipeline_s0.spv", "bindings": [0, 1], "scalars": [256], "dispatch": (4, 1, 1)},
                {"spv_path": out_dir / "pipeline_s1.spv", "bindings": [1, 2], "scalars": [256], "dispatch": (4, 1, 1)},
            ],
            [pin, [0] * 256, [0] * 256],
        )[2]
        for i, got in enumerate(out_pipe):
            exp = exact_fma_bits(exact_sqrt_bits(f32_bits(float(i))), f32_bits(2.0), f32_bits(1.0))
            require(got == exp, f"{kind}: pipeline[{i}] got=0x{got:08x} exp=0x{exp:08x}")
        results["pipeline"] = out_pipe

        # 9. f32_edge (signed-zero MinF32/MaxF32, NaN propagation, NoContraction vs Fma)
        one_p_eps = 0x3F800001
        neg_one_p_2eps = 0xBF800002
        ea = [0x80000000, 0x00000000, 0x7FC00000, 0x3F800000, 0x00000000, 0x80000000, 0x7FC00000, 0x40000000, one_p_eps, one_p_eps]
        eb = [0x00000000, 0x80000000, 0x3F800000, 0x7FC00000, 0x80000000, 0x00000000, 0x40000000, 0x7FC00000, one_p_eps, one_p_eps]
        ec = [0] * 8 + [neg_one_p_2eps, neg_one_p_2eps]
        res = runner.run_stages(
            [{"spv_path": out_dir / "f32_edge.spv", "bindings": [0, 1, 2, 3], "scalars": [10], "dispatch": (1, 1, 1)}],
            [ea, eb, ec, [0] * 10],
        )[3]
        expected_edge = [0x80000000, 0x80000000, 0x3F800000, 0x3F800000, 0x00000000, 0x00000000, 0x40000000, 0x40000000, 0x00000000, 0x28800000]
        require(res == expected_edge, f"{kind}: f32_edge mismatch got={[hex(x) for x in res]}")
        results["f32_edge"] = res

        # 10. lds_safety (cooperative zero-init + immutable zero-sentinel + dynamic misaligned/OOB + concurrent write)
        res = runner.run_stages(
            [{"spv_path": out_dir / "lds_safety.spv", "bindings": [0], "scalars": [1, 16], "dispatch": (1, 1, 1)}],
            [[0xAAAAAAAA] * 5],
        )[0]
        require(res == [0, 0, 0, 0x12345678, 0xCAFEBABE], f"{kind}: lds_safety mismatch got={[hex(x) for x in res]}")
        results["lds_safety"] = res

        # 11. f32_rcp_sqrt (4,096 deterministic normal, subnormal, subnormal-output & special inputs: unconditional 0-ULP RcpF32/SqrtF32 + control-flow EqF32)
        rs_in = [
            0x3F1EEBFB, 0x3FFFFFFF, 0x3F800001, 0x407FFFFF, 0x00800000, 0x7E800000, 0x80800000, 0xFE800000,
            0x00000000, 0x80000000, 0x7F800000, 0xFF800000, 0x7FC00000,
            0x00000001, 0x00000002, 0x00000003, 0x00200000, 0x00200001, 0x003FFFFF, 0x00400000, 0x007FFFFE, 0x007FFFFF,
            0x80000001, 0x80000003, 0x80200000, 0x80200001, 0x80400000, 0x807FFFFF,
            0x7E800001, 0x7E800002, 0x7EC00000, 0x7F000000, 0x7F000001, 0x7F7FFFFE, 0x7F7FFFFF,
            0xFE800001, 0xFE800002, 0xFF000000, 0xFF7FFFFE, 0xFF7FFFFF,
        ]
        for idx in range(4096 - len(rs_in)):
            exp = 1 + ((idx * 131) % 252)
            mant = (idx * 2049 + (idx // 17) * 53 + ((idx * 17) & 7)) & 0x7FFFFF
            sgn = 0x80000000 if (idx % 5 == 4) else 0
            rs_in.append(sgn | (exp << 23) | mant)
        rs_exp_rcp = [exact_rcp_bits(w) for w in rs_in]
        rs_exp_sqrt = [exact_sqrt_bits(w) for w in rs_in]
        rs_stages = runner.run_stages(
            [{"spv_path": out_dir / "f32_rcp_sqrt.spv", "bindings": [0, 1, 2, 3, 4], "scalars": [4096], "dispatch": (64, 1, 1)}],
            [rs_in, [0] * 4096, [0] * 4096, [0] * 4096, rs_exp_rcp],
        )
        rcp_got, sqrt_got, eq_got = rs_stages[1], rs_stages[2], rs_stages[3]
        for idx, (inp, rg, sg, eg, re, se) in enumerate(zip(rs_in, rcp_got, sqrt_got, eq_got, rs_exp_rcp, rs_exp_sqrt)):
            is_nan_inp = ((inp & 0x7FFFFFFF) > 0x7F800000)
            if is_nan_inp:
                require((rg & 0x7FFFFFFF) > 0x7F800000 and (sg & 0x7FFFFFFF) > 0x7F800000 and eg == 0, f"{kind}: NaN mismatch at {idx}")
            else:
                require(rg == re, f"{kind}: RcpF32[{idx}] in=0x{inp:08x} got=0x{rg:08x} exp=0x{re:08x}")
                require(eg == 1, f"{kind}: EqF32(rcp) branch mismatch at {idx} in=0x{inp:08x} got={eg}")
                if (inp & 0x80000000) and (inp & 0x7FFFFFFF) != 0:
                    require((sg & 0x7FFFFFFF) > 0x7F800000, f"{kind}: negative sqrt not NaN at {idx}")
                else:
                    require(sg == se, f"{kind}: SqrtF32[{idx}] in=0x{inp:08x} got=0x{sg:08x} exp=0x{se:08x}")
        results["f32_rcp_sqrt_rcp"] = rcp_got
        results["f32_rcp_sqrt_eq"] = eq_got
        results["f32_rcp_sqrt_sqrt"] = [w if (w & 0x7FFFFFFF) <= 0x7F800000 else 0x7FC00000 for w in sqrt_got]

        # 12. f32_denorm (SPV_KHR_float_controls DenormPreserve 32 when supported)
        ran_count = 11
        if runner.denorm_preserve_f32:
            da = [0x00000001, 0x80000001, 0x00000004, 0x00000003]
            db = [0x00000001, 0x00000001, 0x3F000000, 0x3F000000]
            res = runner.run_stages(
                [{"spv_path": out_dir / "f32_denorm.spv", "bindings": [0, 1, 2], "scalars": [4], "dispatch": (1, 1, 1)}],
                [da, db, [0] * 4],
            )[2]
            require(res == [0x00000002, 0x00000000, 0x00000002, 0x00000002], f"{kind}: f32_denorm mismatch got={[hex(x) for x in res]}")
            results["f32_denorm"] = res
            ran_count = 12
        else:
            print(f"vulkan[{kind}]: shaderDenormPreserveFloat32=0; denorm-preserve test skipped", flush=True)

        print(f"vulkan[{kind}]: ALL {ran_count} compute tests PASSED", flush=True)
        return results
    finally:
        runner.close()


# ---- ICD discovery & kernel fault audit helpers

def find_icd_files(stem: str) -> list[str]:
    dirs = [
        "/run/opengl-driver/share/vulkan/icd.d",
        "/usr/share/vulkan/icd.d",
        "/etc/vulkan/icd.d",
        "/etc/xdg/vulkan/icd.d",
    ]
    found: list[str] = []
    for d in dirs:
        for p in sorted(glob.glob(f"{d}/*{stem}*.json")):
            if p not in found:
                found.append(p)
    return found


def run_worker_subprocess(out_dir: Path, kind: str, icd_path: str | None) -> tuple[int, dict[str, list[int]] | None, str]:
    with tempfile.NamedTemporaryFile(prefix=f"vk-{kind}-", suffix=".json", delete=False) as tf:
        res_file = Path(tf.name)
    try:
        env = dict(os.environ)
        if icd_path is not None:
            env["VK_ICD_FILENAMES"] = icd_path
        cmd = [sys.executable, str(Path(__file__).resolve()), "--worker-dir", str(out_dir), "--worker-kind", kind, "--worker-out", str(res_file)]
        proc = subprocess.run(cmd, env=env, capture_output=True, text=True, timeout=60)
        if proc.stdout:
            print(proc.stdout, end="", flush=True)
        if proc.returncode == 0 and res_file.exists() and res_file.stat().st_size > 0:
            return 0, json.loads(res_file.read_text()), proc.stderr
        return proc.returncode, None, proc.stderr
    finally:
        res_file.unlink(missing_ok=True)


def run_backend(out_dir: Path, kind: str, icd_stem: str) -> tuple[bool, dict[str, list[int]] | None]:
    # Try explicit ICDs first so Lavapipe and RADV stay completely isolated, then fallback to system default.
    candidates: list[str | None] = [*find_icd_files(icd_stem), None]
    last_err = ""
    for icd in candidates:
        rc, res, err = run_worker_subprocess(out_dir, kind, icd)
        if rc == 0 and res is not None:
            return True, res
        last_err = err.strip()
        if rc != 3:  # rc=3 means LookupError (matching device type not in this ICD)
            raise RuntimeError(f"Vulkan {kind} worker failed (icd={icd}):\n{last_err}")
    return False, None


def read_kernel_gpu_faults(since_epoch: float | None) -> tuple[bool, list[str], str]:
    if shutil.which("journalctl") is None:
        return False, [], "journalctl unavailable"
    cmd = ["journalctl", "-k", "--no-pager", "-o", "short-unix"]
    if since_epoch is not None:
        cmd.extend(["--since", f"@{int(since_epoch)}"])
    else:
        cmd.extend(["-n", "50"])
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=10)
    err_lo = proc.stderr.lower()
    if proc.returncode != 0:
        return False, [], f"journalctl exited {proc.returncode}"
    if "insufficient permissions" in err_lo or "not seeing messages" in err_lo:
        return False, [], "insufficient permissions for kernel journal"
    bad_terms = ("amdgpu: [gfxhub]", "GPU reset", "ring gfx", "ring comp", "page fault", "soft_recovery", "VM_L2_PROTECTION_FAULT")
    faults = [line for line in proc.stdout.splitlines() if any(term in line for term in bad_terms)]
    return True, faults, ""


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", nargs="?", type=Path)
    parser.add_argument("--require-spirv-val", action="store_true")
    parser.add_argument("--require-lavapipe", action="store_true")
    parser.add_argument("--require-radv", action="store_true")
    parser.add_argument("--skip-radv", action="store_true")
    parser.add_argument("--worker-dir", type=Path, help=argparse.SUPPRESS)
    parser.add_argument("--worker-kind", choices=("cpu", "gpu"), help=argparse.SUPPRESS)
    parser.add_argument("--worker-out", type=Path, help=argparse.SUPPRESS)
    args = parser.parse_args()

    if args.worker_dir is not None:
        try:
            res = exercise_vulkan(args.worker_dir, args.worker_kind)
        except VulkanDeviceUnavailableError as exc:
            print(str(exc), file=sys.stderr)
            sys.exit(3)
        args.worker_out.write_text(json.dumps(res))
        return

    if args.require_radv and args.skip_radv:
        parser.error("--require-radv and --skip-radv are mutually exclusive")

    if args.compiler is None:
        parser.error("compiler path is required")

    with tempfile.TemporaryDirectory(prefix="disp-gpu-") as work:
        work_path = Path(work)
        out_dir = work_path / "out"
        out_dir.mkdir()
        start = time.monotonic()
        subprocess.run(
            [str(args.compiler.resolve()), "run", "--raw", "--allow-write=out", str(ROOT / "test/gpu/programs.disp")],
            env=dict(os.environ, DISP_ROOT=str(ROOT)),
            cwd=work_path,
            check=True,
            timeout=300,
        )
        spv_files = sorted(out_dir.glob("*.spv"))
        require(len(spv_files) == 13, f"expected 13 .spv shaders, found {len(spv_files)}: {spv_files}")
        print(f"emitted {len(spv_files)} SPIR-V 1.3 modules in {time.monotonic() - start:.2f}s", flush=True)

        for spv in spv_files:
            validate_spirv_file(spv)
        spirv_val = shutil.which("spirv-val")
        mut_count, pos_count = verify_spirv_validator_mutations(out_dir, spirv_val=spirv_val)
        print(
            f"python SPIR-V 1.3 validator: ALL {len(spv_files)} modules ok "
            f"({mut_count} mutation rejections + {pos_count} positive SPIR-V checks verified)",
            flush=True,
        )

        if spirv_val is not None:
            for spv in spv_files:
                subprocess.run([spirv_val, "--target-env", "vulkan1.1", str(spv)], check=True, timeout=30)
            print(
                f"spirv-val (--target-env vulkan1.1): ALL {len(spv_files)} modules + "
                f"{mut_count} mutations + {pos_count} positive checks ok",
                flush=True,
            )
        elif args.require_spirv_val:
            raise RuntimeError("spirv-val not found in PATH")
        else:
            print("spirv-val not found in PATH; skipped", flush=True)

        try:
            ctypes.CDLL("libvulkan.so.1")
        except OSError as exc:
            if args.require_lavapipe or args.require_radv:
                raise RuntimeError(f"libvulkan.so.1 unavailable: {exc}") from exc
            print("libvulkan.so.1 unavailable; Vulkan execution skipped", flush=True)
            return

        # Tier 1a: ALWAYS run CPU Lavapipe FIRST
        cpu_ok, cpu_res = run_backend(out_dir, "cpu", "lvp_icd")
        if not cpu_ok:
            if args.require_lavapipe:
                raise RuntimeError("Lavapipe CPU Vulkan ICD not found")
            print("Lavapipe CPU ICD not found; skipping CPU Vulkan execution", flush=True)

        # Tier 1b: ONLY run live GPU RADV AFTER Lavapipe passes cleanly (or was unavailable when not required)
        if not args.skip_radv:
            t_before = time.time() - 1.0
            gpu_ok, gpu_res = run_backend(out_dir, "gpu", "radeon_icd")
            if gpu_ok and gpu_res is not None:
                journal_ok, faults, journal_reason = read_kernel_gpu_faults(t_before)
                if faults:
                    raise RuntimeError("Kernel reported GPU fault during RADV run:\n" + "\n".join(faults))
                fault_msg = "0 kernel faults verified" if journal_ok else f"kernel journal check unavailable ({journal_reason})"
                if cpu_res is not None:
                    for k in ("vadd", "vadd_small", "saxpy", "diverge", "reduce", "matmul", "mandelbrot", "pipeline", "f32_edge", "lds_safety", "f32_rcp_sqrt_rcp", "f32_rcp_sqrt_eq", "f32_rcp_sqrt_sqrt"):
                        require(gpu_res[k] == cpu_res[k], f"RADV vs Lavapipe bit mismatch on {k}")
                    print(f"RADV vs Lavapipe parity + {fault_msg}", flush=True)
                else:
                    print(f"RADV execution passed (CPU comparison skipped; {fault_msg})", flush=True)
            elif args.require_radv:
                raise RuntimeError("RADV discrete GPU Vulkan ICD not found")
            else:
                print("Discrete GPU Vulkan ICD not found; RADV execution skipped", flush=True)


if __name__ == "__main__":
    main()
