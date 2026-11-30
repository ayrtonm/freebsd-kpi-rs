/*-
 * SPDX-License-Identifier: BSD-2-Clause
 *
 * Copyright (c) 2024 Ayrton Muñoz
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
use crate::bindings::{sglist, sglist_seg};
use crate::boxed::Box;
use crate::bus::dma::BusDmaMem;
use crate::ffi::{Ptr, Refcounted};
use crate::malloc::MallocFlags;
use crate::prelude::*;
use core::cell::Cell;
use core::ffi::c_void;
use core::marker::PhantomData;
use core::mem::size_of;
use core::num::{Saturating, Wrapping};
use core::{array, ptr, slice};

// TODO: drop the Copy bound to allow impl Pod for atomics
/// Plain-ol-data which is valid for any bitpattern and has no implicit padding
///
/// # Implementation Safety
///
/// This may only be implemented for types that are valid for an arbitrary bitpattern. Typically
/// this will be a struct consisting of other types implementing `Pod`. Unions may also implement it
/// if all variants impl `Pod` and have the same size. Usually enums cannot implement `Pod` since
/// the arbitrary bitpattern also covers the discriminant. Tuples also cannot implement it.
///
/// If you're defining a struct yourself wrap the type definition in `define_pod_struct!` to get
/// this implemented safely for free. If the type has implicit padding you'll get a compiler error.
pub unsafe trait Pod: Sized + Copy + 'static {
    fn from_bytes(b: &[u8]) -> Result<&Self> {
        if b.len() < size_of::<Self>() {
            return Err(EINVAL);
        }
        Ok(unsafe { b.as_ptr().cast::<Self>().as_ref().unwrap() })
    }
    fn from_bytes_mut(b: &mut [u8]) -> Result<&mut Self> {
        if b.len() < size_of::<Self>() {
            return Err(EINVAL);
        }
        Ok(unsafe { b.as_mut_ptr().cast::<Self>().as_mut().unwrap() })
    }
}

macro_rules! impl_pod_for {
    ($($ty:ty)*) => {
        $(unsafe impl Pod for $ty {})*
        $(unsafe impl Pod for Wrapping<$ty> {})*
        $(unsafe impl Pod for Saturating<$ty> {})*
        $(unsafe impl<const N: usize> Pod for [$ty; N] {})*
    };
}

impl_pod_for! {
    u8 u16 u32 u64 u128 usize
    i8 i16 i32 i64 i128 isize
}

unsafe impl Pod for () {}
unsafe impl<T: 'static> Pod for PhantomData<T> {}

unsafe impl Pod for bindings::vmmctl_vm_create {}
unsafe impl Pod for bindings::vmmctl_vm_destroy {}
unsafe impl Pod for bindings::vm_run {}
unsafe impl Pod for bindings::vm_suspend {}

// TODO: Move all Pod stuff somewhere else (maybe the ffi module)
pub const fn assert_is_pod<T: Pod>() {}

#[cfg(feature = "freebsd_15")]
type SgListSegSize = u16;
#[cfg(feature = "freebsd_main")]
type SgListSegSize = u32;

pub struct SgContext<T, U: Refcounted> {
    data: T,
    dma_owner: Cell<Option<Ptr<U>>>,
}

impl<T, U: Refcounted> SgContext<T, U> {
    pub fn new(data: T, flags: MallocFlags) -> Result<Box<Self, M_DEVBUF>> {
        let dma_owner = Cell::new(None);
        Box::try_new(Self { data, dma_owner }, M_DEVBUF, flags)
    }

    pub fn data(&self) -> &T {
        &self.data
    }
}

pub struct SgList<T, U: Refcounted, const N: usize> {
    ctx: Box<SgContext<T, U>, M_DEVBUF>,
    sg: Cell<sglist>,
    segs: Cell<[sglist_seg; N]>,
    read_end: Cell<Option<SgListSegSize>>,
}

impl<T, U: Refcounted, const N: usize> SgList<T, U, N> {
    pub fn new(ctx: Box<SgContext<T, U>, M_DEVBUF>) -> Self {
        const {
            assert!(N <= u16::MAX as usize);
        }
        ctx.dma_owner.set(None);
        let mut sg = sglist::default();
        sg.sg_maxseg = N.try_into().unwrap();
        Self {
            ctx,
            sg: Cell::new(sg),
            segs: Cell::new([sglist_seg::default(); N]),
            read_end: Cell::new(None),
        }
    }

    pub fn data(&self) -> &T {
        self.ctx.data()
    }

    fn check_in_data<V>(&self, src: &V) -> Result<()> {
        let start = ptr::from_ref(&self.ctx.data).addr();
        let src = ptr::from_ref(src).addr();
        if src < start || src + size_of::<V>() > start + size_of::<T>() {
            return Err(EINVAL);
        }
        Ok(())
    }

    fn append_raw_readable(&self, ptr: *mut c_void, len: usize) -> Result<()> {
        if self.read_end.get().is_some() {
            return Err(EINVAL);
        }
        if len == 0 {
            return Ok(());
        }
        let res = unsafe { bindings::sglist_append(self.as_ptr(), ptr, len) };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        Ok(())
    }

    fn append_raw_writeable(&self, ptr: *mut c_void, len: usize) -> Result<()> {
        if len == 0 {
            return Ok(());
        }
        if self.read_end.get().is_some() {
            let res = unsafe { bindings::sglist_append(self.as_ptr(), ptr, len) };
            if res != 0 {
                return Err(ErrCode::from(res));
            }
            return Ok(());
        }
        let start = self.sg.get().sg_nseg;
        if start as usize >= N {
            return Err(EFBIG);
        }
        let mut tail = sglist::default();
        tail.sg_segs = self
            .segs
            .as_ptr()
            .cast::<sglist_seg>()
            .wrapping_add(start as usize);
        tail.sg_maxseg = (N - start as usize) as SgListSegSize;
        let res = unsafe { bindings::sglist_append(&raw mut tail, ptr, len) };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        let mut sg = self.sg.get();
        sg.sg_nseg += tail.sg_nseg;
        self.sg.set(sg);
        self.read_end.set(Some(start));
        Ok(())
    }

    pub fn append_readable<V: Pod>(&self, src: &V) -> Result<()> {
        self.check_in_data(src)?;
        let ptr = ptr::from_ref(src).cast_mut().cast::<c_void>();
        self.append_raw_readable(ptr, size_of::<V>())
    }

    pub fn append_writeable<V: Pod>(&self, src: &V) -> Result<()> {
        self.check_in_data(src)?;
        let ptr = ptr::from_ref(src).cast_mut().cast::<c_void>();
        self.append_raw_writeable(ptr, size_of::<V>())
    }

    pub fn append_readable_dma(&self, mem: BusDmaMem<U>) -> Result<()> {
        let (ptr, len, dma_owner) = BusDmaMem::into_parts(mem);
        let held = self.ctx.dma_owner.replace(None);
        if let Some(held_ptr) = &held {
            if !Ptr::ptr_eq(held_ptr, &dma_owner) {
                self.ctx.dma_owner.set(held);
                return Err(EBUSY);
            }
        }
        if let Err(e) = self.append_raw_readable(ptr.as_ptr().cast::<c_void>(), len) {
            self.ctx.dma_owner.set(held);
            return Err(e);
        }
        self.ctx.dma_owner.set(Some(held.unwrap_or(dma_owner)));
        Ok(())
    }

    pub fn as_ptr(&self) -> *mut sglist {
        let mut sg = self.sg.get();
        sg.sg_segs = self.segs.as_ptr().cast::<sglist_seg>();
        self.sg.set(sg);
        self.sg.as_ptr()
    }

    pub fn nseg_readable(&self) -> u32 {
        self.read_end.get().unwrap_or(self.sg.get().sg_nseg) as u32
    }

    pub fn nseg_writeable(&self) -> u32 {
        match self.read_end.get() {
            Some(r) => (self.sg.get().sg_nseg - r) as u32,
            None => 0,
        }
    }

    pub fn context_ptr(&self) -> *mut SgContext<T, U> {
        self.ctx.0.as_ptr()
    }
}

pub struct LocalSgList<'a, const N: usize> {
    sg: sglist,
    segs: [sglist_seg; N],
    read_end: Option<SgListSegSize>,
    _marker: PhantomData<&'a mut ()>,
}

impl<'a, const N: usize> LocalSgList<'a, N> {
    pub fn new() -> Self {
        const {
            assert!(N <= u16::MAX as usize);
        }
        let mut sg = sglist::default();
        sg.sg_maxseg = N.try_into().unwrap();
        let segs = array::from_fn(|_| sglist_seg::default());
        LocalSgList {
            sg,
            segs,
            read_end: None,
            _marker: PhantomData,
        }
    }

    pub fn as_ptr(&mut self) -> *mut sglist {
        self.sg.sg_segs = self.segs.as_mut_ptr();
        (&raw const self.sg).cast_mut()
    }

    pub fn nseg_readable(&self) -> u32 {
        let res = match self.read_end {
            Some(r) => r,
            None => self.sg.sg_nseg,
        };
        res as u32
    }

    pub fn nseg_writeable(&self) -> u32 {
        let res = match self.read_end {
            Some(r) => self.sg.sg_nseg - r,
            None => 0,
        };
        res as u32
    }

    pub fn append_readable<T: Pod>(&mut self, buf: &'a T) -> Result<()> {
        self.append_readable_slice(slice::from_ref(buf))
    }

    pub fn append_readable_slice<T: Pod>(&mut self, buf: &'a [T]) -> Result<()> {
        // FIXME: This is only a virtqueue requirement
        if self.read_end.is_some() {
            return Err(EINVAL);
        }
        let len = size_of_val(buf);
        if len == 0 {
            return Ok(());
        }
        self.sg.sg_segs = self.segs.as_mut_ptr();
        let sg_ptr = &raw mut self.sg;
        let buf_ptr = buf.as_ptr().cast_mut();
        let res = unsafe { bindings::sglist_append(sg_ptr, buf_ptr.cast::<c_void>(), len) };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        Ok(())
    }

    pub fn append_writeable<T: Pod>(&mut self, buf: &'a mut T) -> Result<()> {
        self.append_writeable_slice(slice::from_mut(buf))
    }

    pub fn append_writeable_slice<T: Pod>(&mut self, buf: &'a mut [T]) -> Result<()> {
        let len = size_of_val(buf);
        if len == 0 {
            return Ok(());
        }
        let nseg_readable = self.sg.sg_nseg;
        let first = self.read_end.is_none();
        self.sg.sg_segs = self.segs.as_mut_ptr();

        let mut tail = sglist::default();
        let sg_ptr = if first {
            let start = nseg_readable as usize;
            if start >= self.segs.len() {
                return Err(EFBIG);
            }
            tail.sg_segs = self.segs[start..].as_mut_ptr();
            tail.sg_maxseg = (self.segs.len() - start) as SgListSegSize;
            &raw mut tail
        } else {
            &raw mut self.sg
        };
        let buf_ptr = buf.as_mut_ptr();
        let res = unsafe { bindings::sglist_append(sg_ptr, buf_ptr.cast::<c_void>(), len) };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        if first {
            self.sg.sg_nseg += tail.sg_nseg;
            self.read_end = Some(nseg_readable);
        }
        Ok(())
    }
}
