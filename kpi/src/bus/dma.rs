/*-
 * SPDX-License-Identifier: BSD-2-Clause
 *
 * Copyright (c) 2025 Ayrton Muñoz
 * All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 * 1. Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 * 2. Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the distribution.
 *
 * THIS SOFTWARE IS PROVIDED BY THE AUTHOR AND CONTRIBUTORS ``AS IS'' AND
 * ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 * ARE DISCLAIMED.  IN NO EVENT SHALL THE AUTHOR OR CONTRIBUTORS BE LIABLE
 * FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
 * DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS
 * OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION)
 * HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
 * LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY
 * OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF
 * SUCH DAMAGE.
 */

use crate::ErrCode;
use crate::bindings::{
    bus_addr_t, bus_dma_lock_t, bus_dma_segment_t, bus_dma_tag_t, bus_dmamap_t, bus_size_t,
};
use crate::device::Device;
use crate::ffi::{Ptr, Refcounted};
use crate::prelude::*;
use core::any::TypeId;
use core::ffi::{c_int, c_void};
use core::mem::transmute;
use core::ops::{BitOr, Range};
use core::ptr::{NonNull, null_mut};

// This callback is invoked once per registration so just recreate the Ptr and let the callback drop it.
pub type BusDmaMapFn<T> = extern "C" fn(Ptr<T>, &bus_dma_segment_t, c_int, c_int);
type RawBusDmaMapFn = unsafe extern "C" fn(*mut c_void, *mut bus_dma_segment_t, c_int, c_int);

#[must_use]
#[derive(Debug)]
pub struct BusDmaTagBuilder {
    parent: BusDmaTag,
    alignment: Option<bus_size_t>,
    bounds: Option<bus_addr_t>,
    addr: Option<Range<bus_addr_t>>,
    maxsize: Option<bus_size_t>,
    nsegments: Option<usize>,
    maxsegsz: Option<bus_size_t>,
    flags: Option<BusDmaFlags>,
    lockfunc: Option<bus_dma_lock_t>,
    lockfunc_arg: *mut c_void,
}

impl BusDmaTagBuilder {
    pub fn alignment(mut self, alignment: bus_size_t) -> Self {
        self.alignment = Some(alignment);
        self
    }
    pub fn bounds(mut self, bounds: bus_addr_t) -> Self {
        self.bounds = Some(bounds);
        self
    }
    pub fn addr(mut self, addr: Range<bus_addr_t>) -> Self {
        self.addr = Some(addr);
        self
    }
    pub fn max_size(mut self, maxsize: bus_size_t) -> Self {
        self.maxsize = Some(maxsize);
        self
    }
    pub fn num_segments(mut self, nsegments: usize) -> Self {
        self.nsegments = Some(nsegments);
        self
    }
    pub fn max_seg_size(mut self, maxsegsz: bus_size_t) -> Self {
        self.maxsegsz = Some(maxsegsz);
        self
    }
    pub fn flags(mut self, flags: Option<BusDmaFlags>) -> Self {
        self.flags = flags;
        self
    }
    pub fn lock_func(mut self, func: bus_dma_lock_t, arg: *mut c_void) -> Self {
        self.lockfunc = Some(func);
        self.lockfunc_arg = arg;
        self
    }
    /// Allocates a DMA tag and initializes it according to the arguments.
    pub fn build(self) -> Result<BusDmaTag> {
        let mut tag: bus_dma_tag_t = null_mut();
        let addr = self.addr.unwrap_or(BUS_SPACE_MAXADDR..BUS_SPACE_MAXADDR);
        let flags = match self.flags {
            Some(flags) => flags.0,
            None => 0,
        };
        let res = unsafe {
            bindings::bus_dma_tag_create(
                self.parent.0,
                self.alignment.unwrap_or(1),
                self.bounds.unwrap_or(0),
                addr.start,
                addr.end,
                None,       /* filtfunc */
                null_mut(), /* filtfunc_arg */
                self.maxsize.unwrap_or(bindings::maxphys),
                self.nsegments.unwrap_or(1).try_into().unwrap(),
                self.maxsegsz.unwrap_or(bindings::maxphys),
                flags,
                self.lockfunc.unwrap_or(None),
                self.lockfunc_arg,
                &raw mut tag,
            )
        };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        Ok(BusDmaTag(tag))
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub struct BusDmaTag(bus_dma_tag_t);

impl BusDmaTag {
    pub fn as_ptr(&self) -> bus_dma_tag_t {
        self.0
    }
}

unsafe impl Sync for BusDmaTag {}
unsafe impl Send for BusDmaTag {}

impl Default for BusDmaTag {
    fn default() -> Self {
        Self(null_mut())
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq, Default)]
pub struct BusDmaFlags(pub c_int);

impl BitOr<BusDmaFlags> for BusDmaFlags {
    type Output = BusDmaFlags;

    fn bitor(self, rhs: BusDmaFlags) -> BusDmaFlags {
        Self(self.0 | rhs.0)
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq, Default)]
pub struct BusDmaSyncFlags(pub c_int);

impl BitOr<BusDmaSyncFlags> for BusDmaSyncFlags {
    type Output = BusDmaSyncFlags;

    fn bitor(self, rhs: BusDmaSyncFlags) -> BusDmaSyncFlags {
        Self(self.0 | rhs.0)
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub struct BusDmaMap {
    map: bus_dmamap_t,
    from_dmamem: bool,
}

unsafe impl Send for BusDmaMap {}
unsafe impl Sync for BusDmaMap {}

impl Default for BusDmaMap {
    fn default() -> Self {
        Self {
            map: null_mut(),
            from_dmamem: false,
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
pub struct BusDmaKva<T = c_void>(*mut T);

unsafe impl<T> Send for BusDmaKva<T> {}
unsafe impl<T> Sync for BusDmaKva<T> {}

impl<T> Copy for BusDmaKva<T> {}
impl<T> Clone for BusDmaKva<T> {
    fn clone(&self) -> Self {
        Self(self.0)
    }
}

impl<T> Default for BusDmaKva<T> {
    fn default() -> Self {
        Self(null_mut())
    }
}

impl<T> BusDmaKva<T> {
    pub fn as_ptr(&self) -> *mut T {
        self.0
    }
}

pub struct BusDmaMem<U: Refcounted> {
    ptr: NonNull<u8>,
    len: usize,
    owner: Ptr<U>,
}

impl<U: Refcounted> BusDmaMem<U> {
    pub unsafe fn new(owner: Ptr<U>, ptr: NonNull<u8>, len: usize) -> Self {
        Self { ptr, len, owner }
    }

    pub(crate) fn into_parts(mem: Self) -> (NonNull<u8>, usize, Ptr<U>) {
        (mem.ptr, mem.len, mem.owner)
    }
}

pub mod wrappers {
    use super::*;
    use crate::ErrCode;
    use bindings::bus_dmamap_callback_t;

    gen_newtype! {
        BusDmaFlags as i32,
        BUS_DMA_ALLOCNOW,
        BUS_DMA_WAITOK,
        BUS_DMA_NOWAIT,
        BUS_DMA_COHERENT,
        BUS_DMA_ZERO,
        BUS_DMA_NOCACHE,
    }

    gen_newtype! {
        BusDmaSyncFlags as i32,
        BUS_DMASYNC_PREREAD,
        BUS_DMASYNC_PREWRITE,
        BUS_DMASYNC_POSTREAD,
        BUS_DMASYNC_POSTWRITE,
    }

    pub fn bus_get_dma_tag(dev: &Device) -> BusDmaTag {
        BusDmaTag(unsafe { bindings::bus_get_dma_tag(dev.as_ptr()) })
    }

    pub fn bus_dma_tag_create(parent: BusDmaTag) -> BusDmaTagBuilder {
        BusDmaTagBuilder {
            parent,
            alignment: None,
            bounds: None,
            addr: None,
            maxsize: None,
            nsegments: None,
            maxsegsz: None,
            flags: None,
            lockfunc: None,
            lockfunc_arg: null_mut(),
        }
    }

    pub fn bus_dma_tag_destroy(tag: BusDmaTag) -> Result<()> {
        let res = unsafe { bindings::bus_dma_tag_destroy(tag.0) };
        if res != 0 {
            Err(ErrCode::from(res))
        } else {
            Ok(())
        }
    }

    pub fn bus_dmamap_create(tag: BusDmaTag, flags: Option<BusDmaFlags>) -> Result<BusDmaMap> {
        let flags = match flags {
            Some(flags) => flags.0,
            None => 0,
        };
        let mut map: bus_dmamap_t = null_mut();
        let res = unsafe { bindings::bus_dmamap_create(tag.0, flags, &raw mut map) };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        Ok(BusDmaMap {
            map,
            from_dmamem: false,
        })
    }

    pub fn bus_dmamap_destroy(tag: BusDmaTag, map: BusDmaMap) -> Result<()> {
        if map.from_dmamem {
            return Err(EDOOFUS);
        }
        let res = unsafe { bindings::bus_dmamap_destroy(tag.0, map.map) };
        if res != 0 {
            Err(ErrCode::from(res))
        } else {
            Ok(())
        }
    }

    /// Creates a mapping in device visible address space of buflen bytes of buf, associated with the DMA map map.
    pub fn bus_dmamap_load<T: Refcounted, D>(
        dmat: BusDmaTag,
        map: BusDmaMap,
        kva: BusDmaKva<D>,
        len: bus_size_t,
        callback: Option<BusDmaMapFn<T>>,
        arg: Ptr<T>,
        flags: Option<BusDmaFlags>,
    ) -> Result<()> {
        let flags = match flags {
            Some(flags) => flags.0,
            None => 0,
        };
        let callback =
            unsafe { transmute::<Option<BusDmaMapFn<T>>, bus_dmamap_callback_t>(callback) };
        assert!(TypeId::of::<bus_dmamap_callback_t>() == TypeId::of::<Option<RawBusDmaMapFn>>());
        let arg_ptr = Ptr::into_raw(arg);
        let res = unsafe {
            bindings::bus_dmamap_load(
                dmat.0,
                map.map,
                kva.as_ptr().cast::<c_void>(),
                len,
                callback,
                arg_ptr.cast::<c_void>(),
                flags,
            )
        };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        Ok(())
    }

    pub fn bus_dmamap_unload(tag: BusDmaTag, map: BusDmaMap) {
        unsafe { bindings::bus_dmamap_unload(tag.0, map.map) }
    }

    /// Allocates memory that is mapped into KVA at the address returned in vaddr
    pub fn bus_dmamem_alloc<T>(
        dmat: BusDmaTag,
        flags: BusDmaFlags,
    ) -> Result<(BusDmaMap, BusDmaKva<T>)> {
        let mut map: bus_dmamap_t = null_mut();
        let mut vaddr: *mut c_void = null_mut();
        let res =
            unsafe { bindings::bus_dmamem_alloc(dmat.0, &raw mut vaddr, flags.0, &raw mut map) };
        if res != 0 {
            Err(ErrCode::from(res))
        } else {
            let map = BusDmaMap {
                map,
                from_dmamem: true,
            };
            let mem = BusDmaKva(vaddr.cast::<T>());
            Ok((map, mem))
        }
    }

    pub fn bus_dmamem_free(tag: BusDmaTag, mem: BusDmaKva, map: BusDmaMap) -> Result<()> {
        if !map.from_dmamem {
            return Err(EDOOFUS);
        }
        unsafe { bindings::bus_dmamem_free(tag.0, mem.as_ptr(), map.map) };
        Ok(())
    }

    pub fn bus_dmamap_sync(dmat: BusDmaTag, map: BusDmaMap, flags: BusDmaSyncFlags) {
        unsafe { bindings::bus_dmamap_sync(dmat.0, map.map, flags.0) }
    }
}
