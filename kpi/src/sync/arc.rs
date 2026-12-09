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

use crate::ffi::{PinnedFields, Ptr, Refcounted};
use crate::malloc::{Malloc, MallocFlags};
use crate::prelude::*;
use core::ffi::c_void;
use core::fmt;
use core::fmt::{Debug, Formatter};
use core::marker::PhantomData;
use core::ops::Deref;
use core::pin::Pin;
use core::ptr::{NonNull, drop_in_place};
use core::sync::atomic::{AtomicUsize, Ordering, fence};

#[repr(C)]
pub struct InnerArc<T, M = M_DEVBUF> {
    pub(crate) t: T,
    pub(crate) count: AtomicUsize,
    _mtype: PhantomData<fn() -> M>,
}

impl<T, M> InnerArc<T, M> {
    /// Get a pinned reference.
    pub fn as_pin(&self) -> Pin<&T> {
        unsafe { Pin::new_unchecked(&self.t) }
    }

    /// Get a helper struct that provides access to `T`'s fields as pinned references.
    ///
    /// This is only available if the `T` struct was defined with the `define_pinned_struct!` macro.
    pub fn pin_field(&self) -> T::ProjHelper<'_>
    where
        T: PinnedFields,
    {
        self.as_pin().pin_field()
    }
}

// Formats an InnerArc<T> as if it were a `T`
impl<T: Debug, M> Debug for InnerArc<T, M> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        Debug::fmt(&self.t, f)
    }
}

unsafe impl<T: Sync, M> Sync for InnerArc<T, M> {}
unsafe impl<T: Send, M> Send for InnerArc<T, M> {}

unsafe impl<T, M: Malloc> Refcounted for InnerArc<T, M> {
    fn refcount(t: &Self) -> Option<&AtomicUsize> {
        Some(&t.count)
    }
    fn acquire_ref(t: &Self) {
        t.count.fetch_add(1, Ordering::Relaxed);
    }
    unsafe fn release_ref(ptr: NonNull<Self>) -> bool {
        let inner_ptr = ptr.as_ptr();
        let last = unsafe { (*inner_ptr).count.fetch_sub(1, Ordering::Release) } == 1;
        if last {
            fence(Ordering::Acquire);
            unsafe { drop_in_place(&raw mut (*inner_ptr).t) };
            unsafe { free(inner_ptr.cast::<c_void>(), M::malloc_type()) }
        }
        last
    }
}

impl<T, M> Deref for InnerArc<T, M> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        &self.t
    }
}

/// A pointer to an object on the heap which owns a refcount to its pointee.
///
/// `Arc` stands for 'Atomically Reference Counted' so this is thread-safe.
pub type Arc<T, M = M_DEVBUF> = Ptr<InnerArc<T, M>>;

impl<T, M: Malloc> Arc<T, M> {
    /// Creates a new `Arc<T>`.
    ///
    /// Allocates space on the heap for the `T` as well as the `Arc`'s metadata. `flags` must
    /// contain `M_WAITOK`.
    pub fn new(t: T, mtype: M, flags: MallocFlags) -> Self {
        // Without this assert this would only panic under actual OOM which could be hard to repro
        assert!(!flags.contains(M_NOWAIT));
        Self::try_new(t, mtype, flags).unwrap()
    }

    /// Attempts to creates a new `Arc<T>`.
    ///
    /// `flags` must contain either `M_NOWAIT` or `M_WAITOK`.
    pub fn try_new(t: T, _mtype: M, flags: MallocFlags) -> Result<Self> {
        // Ensure alignment is doable since malloc_aligned only KASSERTs it's <= PAGE_SIZE
        const { assert!(align_of::<T>() as u64 <= PAGE_SIZE) };
        // Can't have these flags missing or both set
        if flags.contains(M_NOWAIT) == flags.contains(M_WAITOK) {
            return Err(EDOOFUS);
        }
        let t_size = size_of::<InnerArc<T, M>>();
        let t_align = align_of::<InnerArc<T, M>>();
        let void_ptr = malloc_aligned(t_size, t_align, M::malloc_type(), flags);
        match NonNull::new(void_ptr) {
            Some(nonnull_void_ptr) => {
                let inner_ptr = nonnull_void_ptr.cast::<InnerArc<T, M>>();
                let inner = InnerArc {
                    t,
                    count: AtomicUsize::new(1),
                    _mtype: PhantomData,
                };
                unsafe { inner_ptr.as_ptr().write(inner) };
                Ok(unsafe { Ptr::from_raw(inner_ptr.as_ptr()) })
            }
            None => Err(ENOMEM),
        }
    }

    /// Get a pinned reference.
    pub fn as_pin(&self) -> Pin<&T> {
        self.deref().as_pin()
    }

    /// Get a helper struct that provides access to `T`'s fields as pinned references.
    ///
    /// This is only available if the `T` struct was defined with the `define_pinned_struct!` macro.
    pub fn pin_field(&self) -> T::ProjHelper<'_>
    where
        T: PinnedFields,
    {
        self.as_pin().pin_field()
    }

    #[cfg(test)]
    pub(crate) fn snapshot_refcount(&self) -> usize {
        self.count.load(Ordering::Relaxed)
    }
}

impl<T, M: Malloc> Clone for Arc<T, M> {
    fn clone(&self) -> Self {
        Ptr::from_ref(unsafe { self.0.as_ref() })
    }
}
