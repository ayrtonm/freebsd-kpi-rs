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

//! The `Vec<T>` type for contiguous growable arrays allocated in the heap.

use crate::boxed::Box;
use crate::malloc::{Malloc, MallocFlags};
use crate::prelude::*;
use core::alloc::Layout;
use core::ffi::c_void;
use core::fmt::{Debug, Formatter};
use core::marker::PhantomData;
use core::mem::{forget, swap, replace};
use core::ops::{Deref, DerefMut};
use core::ptr::{NonNull, drop_in_place, read, write};
use core::{fmt, ptr, slice};

/// A growable array of some type T.
pub struct Vec<T, M: Malloc = M_DEVBUF> {
    ptr: NonNull<T>,
    len: usize,
    capacity: usize,
    _malloc: PhantomData<*mut M>,
}

impl<T, M: Malloc> Default for Vec<T, M> {
    /// Constructs an empty `Vec<T>`.
    ///
    /// This method does not allocate.
    fn default() -> Self {
        Self::new()
    }
}

impl<T: Debug, M: Malloc> Debug for Vec<T, M> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        // Use Vec<T>'s Deref impl since it returns a &[T]
        f.debug_struct("Vec")
            .field("contents", &self.deref())
            .field("len", &self.len)
            .field("capacity", &self.capacity)
            .finish()
    }
}

impl<T, M: Malloc> Vec<T, M> {
    /// Constructs an empty `Vec<T>`.
    ///
    /// This method does not allocate since it does not take a `MallocFlags` argument.
    pub const fn new() -> Self {
        Self {
            ptr: NonNull::dangling(),
            len: 0,
            capacity: 0,
            _malloc: PhantomData,
        }
    }

    // Get a pointer to the contents
    pub const fn as_ptr(&self) -> *const T {
        self.ptr.as_ptr()
    }

    pub const fn as_mut_ptr(&mut self) -> *mut T {
        self.ptr.as_ptr()
    }

    pub const fn as_slice(&self) -> &[T] {
        unsafe { slice::from_raw_parts(self.as_ptr(), self.len) }
    }

    pub const fn as_mut_slice(&mut self) -> &mut [T] {
        unsafe { slice::from_raw_parts_mut(self.as_ptr().cast_mut(), self.len) }
    }

    /// Returns the total number of elements the vector can hold without reallocating.
    pub const fn capacity(&self) -> usize {
        self.capacity
    }

    /// Returns the number of elements in the vector.
    pub const fn length(&self) -> usize {
        self.len
    }

    pub fn with_capacity(capacity: usize, mtype: M, flags: MallocFlags) -> Self {
        // Without this assert this would only panic under actual OOM which could be hard to repro
        assert!(!flags.contains(M_NOWAIT));
        Self::try_with_capacity(capacity, mtype, flags).unwrap()
    }

    /// Constructs an empty `Vec<T>` with *exactly* the specified capacity.
    pub fn try_with_capacity(capacity: usize, _mtype: M, flags: MallocFlags) -> Result<Self> {
        // Ensure alignment is doable since malloc_aligned only KASSERTs it's <= PAGE_SIZE
        const { assert!(align_of::<T>() as u64 <= PAGE_SIZE) };
        // Can't have these flags missing or both set
        if flags.contains(M_NOWAIT) == flags.contains(M_WAITOK) {
            return Err(EDOOFUS);
        };
        if capacity == 0 {
            return Ok(Self::new());
        }

        let layout = Layout::array::<T>(capacity).map_err(|_| EINVAL)?;

        let void_ptr = malloc_aligned(layout.size(), layout.align(), M::malloc_type(), flags);
        match NonNull::new(void_ptr) {
            Some(nonnull_void_ptr) => {
                let ptr = nonnull_void_ptr.cast::<T>();
                Ok(Self {
                    ptr,
                    len: 0,
                    capacity,
                    _malloc: PhantomData,
                })
            }
            None => Err(ENOMEM),
        }
    }

    pub fn try_reserve(&mut self, additional: usize, flags: MallocFlags) -> Result<()> {
        let Some(new_capacity) = self.len().checked_add(additional) else {
            return Err(EINVAL);
        };
        if self.capacity >= new_capacity {
            return Ok(());
        }
        self.try_set_capacity(new_capacity, flags)
    }

    fn try_set_capacity(&mut self, capacity: usize, flags: MallocFlags) -> Result<()> {
        let mut new_vec = Self::try_with_capacity(capacity, M::malloc_kind(), flags)?;
        unsafe { ptr::copy_nonoverlapping(self.as_ptr(), new_vec.as_mut_ptr(), self.len) };
        new_vec.len = self.len;
        self.len = 0;
        let _old_vec = replace(self, new_vec);
        Ok(())
    }

    /// Shrinks the capacity of the vector to match its length.
    pub fn shrink_to_fit(&mut self, flags: MallocFlags) {
        // Without this assert this would only panic under actual OOM which could be hard to repro
        assert!(!flags.contains(M_NOWAIT));
        self.try_shrink_to_fit(flags).unwrap()
    }

    pub fn try_shrink_to_fit(&mut self, flags: MallocFlags) -> Result<()> {
        if self.capacity == self.len {
            return Ok(());
        }
        self.try_set_capacity(self.len, flags)
    }

    /// Appends `value` returning `Err` if there isn't enough space to do so without resizing.
    ///
    /// Returns a mutable reference to the appended value on success.
    pub fn push_within_capacity(&mut self, value: T) -> core::result::Result<&mut T, T> {
        if self.len < self.capacity {
            let res_ptr = unsafe {
                let next_ptr = self.as_mut_ptr().add(self.len);
                write(next_ptr, value);
                next_ptr
            };
            self.len += 1;
            Ok(unsafe { &mut *res_ptr })
        } else {
            Err(value)
        }
    }

    pub fn pop(&mut self) -> Option<T> {
        if self.len == 0 {
            return None;
        }
        self.len -= 1;
        Some(unsafe { read(self.as_mut_ptr().add(self.len)) })
    }

    pub fn swap_remove(&mut self, idx: usize) -> T {
        assert!(self.len() != 0);
        let last_idx = self.len() - 1;
        if idx != last_idx {
            let slice = self.as_mut_slice();
            let [x, last] = slice.get_disjoint_mut([idx, last_idx]).unwrap();
            swap(x, last);
        }
        self.pop().unwrap()
    }

    pub fn into_boxed_slice(self, flags: MallocFlags) -> Box<[T], M> {
        // Without this assert this would only panic under actual OOM which could be hard to repro
        assert!(!flags.contains(M_NOWAIT));
        self.try_into_boxed_slice(flags).unwrap()
    }

    pub fn try_into_boxed_slice(mut self, flags: MallocFlags) -> Result<Box<[T], M>> {
        if self.len == 0 {
            return Err(EINVAL);
        }
        self.try_shrink_to_fit(flags)?;
        let fat_ptr = ptr::from_mut(self.deref_mut());
        forget(self);
        Ok(unsafe { Box::from_raw(fat_ptr) })
    }

    pub(crate) unsafe fn from_raw(ptr: *mut T, len: usize) -> Vec<T, M> {
        if len == 0 {
            return Vec::new();
        }
        let ptr = NonNull::new(ptr).unwrap();
        Self {
            ptr,
            len,
            capacity: len,
            _malloc: PhantomData,
        }
    }
}

impl<T: Copy, M: Malloc> Vec<T, M> {
    pub fn fill_with_capacity(value: T, capacity: usize, mtype: M, flags: MallocFlags) -> Self {
        let mut res = Vec::with_capacity(capacity, mtype, flags);
        res.fill_to_capacity(value);
        res
    }

    pub fn fill_to_capacity(&mut self, value: T) {
        while self.len < self.capacity {
            // Should not panic since len < capacity
            assert!(self.push_within_capacity(value).is_ok());
        }
    }
}

impl<T, M: Malloc> Deref for Vec<T, M> {
    type Target = [T];
    fn deref(&self) -> &Self::Target {
        self.as_slice()
    }
}

impl<T, M: Malloc> DerefMut for Vec<T, M> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        self.as_mut_slice()
    }
}

impl<'a, T, M: Malloc> IntoIterator for &'a Vec<T, M> {
    type Item = &'a T;
    type IntoIter = slice::Iter<'a, T>;
    fn into_iter(self) -> <&'a Vec<T> as IntoIterator>::IntoIter {
        // Rely on Deref<[T]> to use core::slice impl
        self.iter()
    }
}

impl<'a, T, M: Malloc> IntoIterator for &'a mut Vec<T, M> {
    type Item = &'a mut T;
    type IntoIter = slice::IterMut<'a, T>;
    fn into_iter(self) -> <&'a mut Vec<T> as IntoIterator>::IntoIter {
        // Rely on DerefMut<[T]> to use core::slice impl
        self.iter_mut()
    }
}

impl<T, M: Malloc> Drop for Vec<T, M> {
    fn drop(&mut self) {
        if self.capacity == 0 {
            return;
        }
        // Drop the initialized elements in place
        for n in 0..self.len {
            unsafe {
                drop_in_place(self.as_mut_ptr().add(n));
            }
        }
        // Don't need to drop the excess capacity in place
        unsafe { free(self.as_mut_ptr().cast::<c_void>(), M::malloc_type()) }
    }
}

unsafe impl<T: Sync, M: Malloc> Sync for Vec<T, M> {}
unsafe impl<T: Send, M: Malloc> Send for Vec<T, M> {}

pub struct VecDeque<T, M: Malloc = M_DEVBUF> {
    head: usize,
    len: usize,
    buf: Vec<T, M>,
}

impl<T, M: Malloc> Drop for VecDeque<T, M> {
    fn drop(&mut self) {
        while self.pop_front().is_some() {}
    }
}

impl<T: Debug, M: Malloc> Debug for VecDeque<T, M> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        let iter = (0..self.len).map(|i| {
            let slot = self.slot(i);
            let ptr = unsafe { self.buf.as_ptr().add(slot) };
            unsafe { &*ptr }
        });
        f.debug_list().entries(iter).finish()
    }
}

impl<T, M: Malloc> VecDeque<T, M> {
    pub const fn new() -> Self {
        Self {
            head: 0,
            len: 0,
            buf: Vec::new(),
        }
    }

    pub fn with_capacity(capacity: usize, mtype: M, flags: MallocFlags) -> Self {
        Self {
            head: 0,
            len: 0,
            buf: Vec::with_capacity(capacity, mtype, flags),
        }
    }

    pub fn try_with_capacity(capacity: usize, mtype: M, flags: MallocFlags) -> Result<Self> {
        let buf = Vec::try_with_capacity(capacity, mtype, flags)?;
        Ok(Self {
            head: 0,
            len: 0,
            buf,
        })
    }

    fn slot(&self, idx: usize) -> usize {
        (self.head + idx) % self.buf.capacity
    }

    pub fn len(&self) -> usize {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    pub fn push_back(&mut self, value: T) -> core::result::Result<&mut T, T> {
        if self.len == self.buf.capacity {
            return Err(value);
        }
        let slot = self.slot(self.len);
        let slot_ptr = unsafe { self.buf.as_mut_ptr().add(slot) };
        unsafe { write(slot_ptr, value) };
        self.len += 1;
        Ok(unsafe { &mut *slot_ptr })
    }

    pub fn pop_front(&mut self) -> Option<T> {
        if self.len == 0 {
            return None;
        }
        let res = unsafe { read(self.buf.as_ptr().add(self.head)) };
        self.head = self.slot(1);
        self.len -= 1;
        Some(res)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tests::LoudDrop;
    use std::ffi::CStr;

    #[test]
    fn small_vec() {
        let mut x: Vec<(u32, LoudDrop)> = Vec::try_with_capacity(3, M_DEVBUF, M_NOWAIT).unwrap();
        let _ = x.push_within_capacity((1, LoudDrop));
        let _ = x.push_within_capacity((2, LoudDrop));
    }

    #[test]
    fn push_within_capacity_pop() {
        let mut x: Vec<&'static CStr> = Vec::new();
        assert_eq!(x.len(), 0);
        assert_eq!(x.capacity(), 0);
        x.try_reserve(5, M_WAITOK).unwrap();
        assert_eq!(x.len(), 0);
        assert_eq!(x.capacity(), 5);
        let _ = x.push_within_capacity(c"hello");
        assert_eq!(x.len(), 1);
        assert_eq!(x.capacity(), 5);
        let _ = x.push_within_capacity(c"world");
        let _ = x.push_within_capacity(c"this");
        let _ = x.push_within_capacity(c"is");
        let _ = x.push_within_capacity(c"reversed");
        assert_eq!(x.pop(), Some(c"reversed"));
        assert_eq!(x.len(), 4);
        assert_eq!(x.capacity(), 5);
        assert_eq!(x.pop(), Some(c"is"));
        assert_eq!(x.pop(), Some(c"this"));
    }

    #[test]
    fn simple_drop() {
        let _x = Vec::<u16>::new();
        // Test that the no-op Drop path works
    }

    #[test]
    fn oom() {
        let x = Vec::<u8>::try_with_capacity(4, M_DEVBUF, M_WAITOK | M_USE_RESERVE);
        assert_eq!(x.err(), Some(ENOMEM));
    }
}
