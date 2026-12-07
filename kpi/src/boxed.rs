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

//! The `Box<T>` type for heap allocation.

use crate::malloc::{Malloc, MallocFlags};
use crate::prelude::*;
use core::cmp::PartialEq;
use core::ffi::c_void;
use core::fmt::{Debug, Formatter};
use core::marker::PhantomData;
use core::mem::{forget, size_of};
use core::ops::{Deref, DerefMut};
use core::pin::Pin;
use core::ptr::{NonNull, drop_in_place, read};
use core::{fmt, slice};

/// A pointer to something on the heap.
///
/// When a `Box<T>` is dropped, the T on the heap is deallocated. The memory layout of this type is
/// equivalent to `void *ptr` in C.
#[repr(C)]
pub struct Box<T: ?Sized, M: Malloc = M_DEVBUF>(pub(crate) NonNull<T>, PhantomData<*mut M>);

// impl Deref to allow using a Box<T> like a T transparently
impl<T: ?Sized, M: Malloc> Deref for Box<T, M> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        unsafe { self.0.as_ref() }
    }
}

impl<T: ?Sized, M: Malloc> DerefMut for Box<T, M> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        unsafe { self.0.as_mut() }
    }
}

impl<T: Debug + ?Sized, M: Malloc> Debug for Box<T, M> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        Debug::fmt(self.deref(), f)
    }
}

impl<T: PartialEq + ?Sized, M: Malloc> PartialEq for Box<T, M> {
    fn eq(&self, other: &Self) -> bool {
        PartialEq::eq(self.deref(), other)
    }
}

impl<T: Eq + ?Sized, M: Malloc> Eq for Box<T, M> {}

unsafe impl<T: Sync + ?Sized, M: Malloc> Sync for Box<T, M> {}
unsafe impl<T: Send + ?Sized, M: Malloc> Send for Box<T, M> {}

impl<T: ?Sized, M: Malloc> Drop for Box<T, M> {
    fn drop(&mut self) {
        let ptr = self.0.as_ptr();
        // Drop everything that the T owns
        unsafe { drop_in_place(ptr) }
        // Deallocate the memory for the T
        unsafe { free(ptr.cast::<c_void>(), M::malloc_type()) }
    }
}

impl<T, M: Malloc> Box<T, M> {
    pub fn new(t: T, mtype: M, flags: MallocFlags) -> Self {
        // Without this assert this would only panic under actual OOM which could be hard to repro
        assert!(!flags.contains(M_NOWAIT));
        Self::try_new(t, mtype, flags).unwrap()
    }

    pub fn try_new(t: T, _mtype: M, flags: MallocFlags) -> Result<Self> {
        // Ensure alignment is doable since malloc_aligned only KASSERTs it's <= PAGE_SIZE
        const { assert!(align_of::<T>() as u64 <= PAGE_SIZE) };
        // Can't have these flags missing or both set
        if flags.contains(M_NOWAIT) == flags.contains(M_WAITOK) {
            return Err(EDOOFUS);
        };
        let t_size = size_of::<T>();
        let t_align = align_of::<T>();
        let void_ptr = malloc_aligned(t_size, t_align, M::malloc_type(), flags);
        match NonNull::new(void_ptr) {
            Some(nonnull_void_ptr) => {
                let boxed_t_ptr = nonnull_void_ptr.cast::<T>();
                unsafe { boxed_t_ptr.write(t) };
                Ok(Self(boxed_t_ptr, PhantomData))
            }
            None => Err(ENOMEM),
        }
    }
}

impl<T: ?Sized, M: Malloc> Box<T, M> {
    pub fn into_pin(b: Self) -> Pin<Self> {
        unsafe { Pin::new_unchecked(b) }
    }

    pub fn into_raw(b: Self) -> *mut T {
        let res = b.0.as_ptr();
        forget(b);
        res
    }

    pub unsafe fn from_raw(ptr: *mut T) -> Self {
        Self(NonNull::new(ptr).unwrap(), PhantomData)
    }
}

impl<'a, T, M: Malloc> IntoIterator for &'a Box<[T], M> {
    type Item = &'a T;
    type IntoIter = slice::Iter<'a, T>;
    fn into_iter(self) -> <&'a Box<[T], M> as IntoIterator>::IntoIter {
        // Rely on Deref<[T]> to use core::slice impl
        self.iter()
    }
}

impl<'a, T, M: Malloc> IntoIterator for &'a mut Box<[T], M> {
    type Item = &'a mut T;
    type IntoIter = slice::IterMut<'a, T>;
    fn into_iter(self) -> <&'a mut Box<[T], M> as IntoIterator>::IntoIter {
        // Rely on DerefMut<[T]> to use core::slice impl
        self.iter_mut()
    }
}

#[derive(Debug)]
pub struct LinkedList<T, M: Malloc = M_DEVBUF> {
    head: Option<NonNull<Node<T>>>,
    tail: Option<NonNull<Node<T>>>,
    len: usize,
    _marker: PhantomData<*mut M>,
}

impl<T, M: Malloc> Default for LinkedList<T, M> {
    fn default() -> Self {
        Self::new()
    }
}

unsafe impl<T: Sync, M: Malloc> Sync for LinkedList<T, M> {}
unsafe impl<T: Send, M: Malloc> Send for LinkedList<T, M> {}

impl<T, M: Malloc> Drop for LinkedList<T, M> {
    fn drop(&mut self) {
        self.clear();
    }
}

impl<T, M: Malloc> LinkedList<T, M> {
    pub const fn new() -> Self {
        Self {
            head: None,
            tail: None,
            len: 0,
            _marker: PhantomData,
        }
    }

    pub fn len(&self) -> usize {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    pub fn clear(&mut self) {
        while self.pop_front().is_some() {}
    }

    pub fn front_mut(&mut self) -> Option<&mut T> {
        self.head_as_mut().map(|node| &mut node.elt)
    }

    pub fn back_mut(&mut self) -> Option<&mut T> {
        self.tail_as_mut().map(|node| &mut node.elt)
    }

    pub fn iter(&self) -> Iter<'_, T> {
        self.into_iter()
    }

    pub fn iter_mut(&mut self) -> IterMut<'_, T> {
        self.into_iter()
    }

    fn head_as_mut(&mut self) -> Option<&mut Node<T>> {
        unsafe { self.head.map(|mut ptr| ptr.as_mut()) }
    }

    fn tail_as_mut(&mut self) -> Option<&mut Node<T>> {
        unsafe { self.tail.map(|mut ptr| ptr.as_mut()) }
    }

    pub fn push_back(&mut self, elt: T, flags: MallocFlags) -> &mut T {
        // Without this assert this would only panic under actual OOM which could be hard to repro
        assert!(!flags.contains(M_NOWAIT));
        self.try_push_back(elt, flags).unwrap()
    }

    pub fn try_push_back(&mut self, elt: T, flags: MallocFlags) -> Result<&mut T> {
        let mut node = Node::new(elt);
        node.prev = self.tail;
        let boxed_node = Box::try_new(node, M::malloc_kind(), flags)?;
        self.len += 1;
        let new_node_ptr = NonNull::new(Box::into_raw(boxed_node)).unwrap();
        if self.tail.is_none() && self.head.is_none() {
            self.head = Some(new_node_ptr);
            self.tail = Some(new_node_ptr);
        } else if let Some(old_tail) = self.tail_as_mut() {
            old_tail.next = Some(new_node_ptr);
            self.tail = Some(new_node_ptr);
        };
        Ok(&mut self.tail_as_mut().unwrap().elt)
    }

    pub fn push_front(&mut self, elt: T, flags: MallocFlags) -> &mut T {
        // Without this assert this would only panic under actual OOM which could be hard to repro
        assert!(!flags.contains(M_NOWAIT));
        self.try_push_front(elt, flags).unwrap()
    }

    pub fn try_push_front(&mut self, elt: T, flags: MallocFlags) -> Result<&mut T> {
        let mut node = Node::new(elt);
        node.next = self.head;
        let boxed_node = Box::try_new(node, M::malloc_kind(), flags)?;
        self.len += 1;
        let new_node_ptr = NonNull::new(Box::into_raw(boxed_node)).unwrap();
        if self.tail.is_none() && self.head.is_none() {
            self.head = Some(new_node_ptr);
            self.tail = Some(new_node_ptr);
        } else if let Some(old_head) = self.head_as_mut() {
            old_head.prev = Some(new_node_ptr);
            self.head = Some(new_node_ptr);
        };
        Ok(&mut self.head_as_mut().unwrap().elt)
    }

    pub fn pop_back(&mut self) -> Option<T> {
        self.tail.map(|node| unsafe { self.unlink_node(node) })
    }

    pub fn pop_front(&mut self) -> Option<T> {
        self.head.map(|node| unsafe { self.unlink_node(node) })
    }

    pub fn cursor_front(&self) -> Cursor<'_, T, M> {
        Cursor {
            index: 0,
            current: self.head,
            list: self,
        }
    }

    pub fn cursor_back(&self) -> Cursor<'_, T, M> {
        Cursor {
            index: self.len.saturating_sub(1),
            current: self.tail,
            list: self,
        }
    }

    pub fn cursor_front_mut(&mut self) -> CursorMut<'_, T, M> {
        CursorMut {
            index: 0,
            current: self.head,
            list: self,
        }
    }

    pub fn cursor_back_mut(&mut self) -> CursorMut<'_, T, M> {
        CursorMut {
            index: self.len.saturating_sub(1),
            current: self.tail,
            list: self,
        }
    }

    unsafe fn unlink_node(&mut self, node: NonNull<Node<T>>) -> T {
        let node_ptr = node.as_ptr();
        let (prev, next) = unsafe { ((*node_ptr).prev, (*node_ptr).next) };
        match prev {
            Some(mut prev) => unsafe { prev.as_mut().next = next },
            None => self.head = next,
        }
        match next {
            Some(mut next) => unsafe { next.as_mut().prev = prev },
            None => self.tail = prev,
        }
        self.len -= 1;
        let elt = unsafe { read(&raw const (*node_ptr).elt) };
        unsafe { free(node_ptr.cast::<c_void>(), M::malloc_type()) };
        elt
    }

    /// Retains only the elements specified by the predicate.
    pub fn retain<F>(&mut self, mut f: F)
    where
        F: FnMut(&T) -> bool,
    {
        let mut cursor = self.cursor_front_mut();
        while let Some(elt) = cursor.current() {
            if f(elt) {
                cursor.move_next();
            } else {
                cursor.remove_current();
            }
        }
    }
}

pub struct Iter<'a, T> {
    next: Option<NonNull<Node<T>>>,
    _marker: PhantomData<&'a T>,
}

impl<'a, T> Iterator for Iter<'a, T> {
    type Item = &'a T;

    fn next(&mut self) -> Option<Self::Item> {
        self.next.map(|node| unsafe {
            let node = node.as_ref();
            self.next = node.next;
            &node.elt
        })
    }
}

impl<'a, T, M: Malloc> IntoIterator for &'a LinkedList<T, M> {
    type Item = &'a T;
    type IntoIter = Iter<'a, T>;

    fn into_iter(self) -> Self::IntoIter {
        Iter {
            next: self.head,
            _marker: PhantomData,
        }
    }
}

pub struct Cursor<'a, T, M: Malloc = M_DEVBUF> {
    index: usize,
    current: Option<NonNull<Node<T>>>,
    list: &'a LinkedList<T, M>,
}

impl<'a, T, M: Malloc> Cursor<'a, T, M> {
    pub fn index(&self) -> Option<usize> {
        self.current.map(|_| self.index)
    }

    pub fn move_next(&mut self) {
        match self.current {
            Some(node) => {
                self.current = unsafe { node.as_ref().next };
                self.index += 1;
            }
            None => {
                self.current = self.list.head;
                self.index = 0;
            }
        }
    }

    pub fn move_prev(&mut self) {
        match self.current {
            Some(node) => {
                self.current = unsafe { node.as_ref().prev };
                self.index = self.index.checked_sub(1).unwrap_or(self.list.len);
            }
            None => {
                self.current = self.list.tail;
                self.index = self.list.len.saturating_sub(1);
            }
        }
    }

    pub fn current(&self) -> Option<&'a T> {
        self.current.map(|node| unsafe { &(*node.as_ptr()).elt })
    }

    pub fn peek_next(&self) -> Option<&'a T> {
        let next = match self.current {
            Some(node) => unsafe { node.as_ref().next },
            None => self.list.head,
        };
        next.map(|node| unsafe { &(*node.as_ptr()).elt })
    }

    pub fn peek_prev(&self) -> Option<&'a T> {
        let prev = match self.current {
            Some(node) => unsafe { node.as_ref().prev },
            None => self.list.tail,
        };
        prev.map(|node| unsafe { &(*node.as_ptr()).elt })
    }
}

pub struct CursorMut<'a, T, M: Malloc = M_DEVBUF> {
    index: usize,
    current: Option<NonNull<Node<T>>>,
    list: &'a mut LinkedList<T, M>,
}

impl<'a, T, M: Malloc> CursorMut<'a, T, M> {
    pub fn index(&self) -> Option<usize> {
        self.as_cursor().index()
    }

    pub fn move_next(&mut self) {
        let mut cursor = self.as_cursor();
        cursor.move_next();
        (self.current, self.index) = (cursor.current, cursor.index);
    }

    pub fn move_prev(&mut self) {
        let mut cursor = self.as_cursor();
        cursor.move_prev();
        (self.current, self.index) = (cursor.current, cursor.index);
    }

    pub fn current(&mut self) -> Option<&mut T> {
        self.current
            .map(|node| unsafe { &mut (*node.as_ptr()).elt })
    }

    pub fn peek_next(&mut self) -> Option<&mut T> {
        let next = match self.current {
            Some(node) => unsafe { node.as_ref().next },
            None => self.list.head,
        };
        next.map(|node| unsafe { &mut (*node.as_ptr()).elt })
    }

    pub fn peek_prev(&mut self) -> Option<&mut T> {
        let prev = match self.current {
            Some(node) => unsafe { node.as_ref().prev },
            None => self.list.tail,
        };
        prev.map(|node| unsafe { &mut (*node.as_ptr()).elt })
    }

    pub fn as_cursor(&self) -> Cursor<'_, T, M> {
        Cursor {
            index: self.index,
            current: self.current,
            list: self.list,
        }
    }

    pub fn remove_current(&mut self) -> Option<T> {
        let node = self.current?;
        self.current = unsafe { node.as_ref().next };
        Some(unsafe { self.list.unlink_node(node) })
    }
}

pub struct IterMut<'a, T> {
    next: Option<NonNull<Node<T>>>,
    _marker: PhantomData<&'a mut T>,
}

impl<'a, T> Iterator for IterMut<'a, T> {
    type Item = &'a mut T;

    fn next(&mut self) -> Option<Self::Item> {
        self.next.map(|node| unsafe {
            let node = &mut *node.as_ptr();
            self.next = node.next;
            &mut node.elt
        })
    }
}

impl<'a, T, M: Malloc> IntoIterator for &'a mut LinkedList<T, M> {
    type Item = &'a mut T;
    type IntoIter = IterMut<'a, T>;

    fn into_iter(self) -> Self::IntoIter {
        IterMut {
            next: self.head,
            _marker: PhantomData,
        }
    }
}

#[derive(Debug, Default)]
struct Node<T> {
    next: Option<NonNull<Node<T>>>,
    prev: Option<NonNull<Node<T>>>,
    elt: T,
}

impl<T> Node<T> {
    pub fn new(elt: T) -> Self {
        Self {
            next: None,
            prev: None,
            elt,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tests::LoudDrop;

    #[test]
    fn boxed() {
        let value = 42;
        let x = Box::try_new(value, M_DEVBUF, M_NOWAIT).unwrap();
        assert_eq!(*x, value);
        println!("{x:?}");
    }

    #[test]
    fn bad_flags() {
        let x = Box::try_new(0xdeadbeefu32, M_DEVBUF, M_NOWAIT | M_WAITOK);
        assert!(x == Err(EDOOFUS));
    }

    #[test]
    fn oom() {
        let x = Box::try_new(111u8, M_DEVBUF, M_WAITOK | M_USE_RESERVE);
        assert!(x == Err(ENOMEM));
    }

    #[test]
    fn round_trip_drop() {
        let y = Box::try_new(LoudDrop, M_DEVBUF, M_NOWAIT).unwrap();
        let y_ptr = Box::into_raw(y);
        let _new_y: Box<LoudDrop> = unsafe { Box::from_raw(y_ptr) };
    }

    #[test]
    fn retain_none_1_elt() {
        let mut list: LinkedList<u32, M_DEVBUF> = LinkedList::new();
        assert_eq!(list.len(), 0);
        list.push_back(1u32, M_WAITOK);
        assert_eq!(list.len(), 1);
        list.retain(|_| false);
        assert_eq!(list.len(), 0);
    }

    #[test]
    fn linked_list_cursor() {
        let mut list: LinkedList<u32, M_DEVBUF> = LinkedList::new();
        for i in 0..5 {
            list.push_back(i, M_WAITOK);
        }
        *list.push_front(9, M_WAITOK) += 1;
        assert_eq!(list.pop_front(), Some(10));
        let mut cur = list.cursor_front_mut();
        while let Some(x) = cur.current() {
            if *x % 2 == 1 {
                cur.remove_current();
            } else {
                cur.move_next();
            }
        }
        assert_eq!(cur.index(), None);
        assert_eq!(cur.peek_prev(), Some(&mut 4));
        let mut cur = list.cursor_back();
        assert_eq!((cur.index(), cur.current()), (Some(2), Some(&4)));
        cur.move_prev();
        cur.move_prev();
        assert_eq!((cur.index(), cur.current()), (Some(0), Some(&0)));
        cur.move_prev();
        assert_eq!((cur.index(), cur.peek_next()), (None, Some(&0)));
        assert_eq!(list.pop_back(), Some(4));
        assert_eq!(list.pop_back(), Some(2));
        assert_eq!(list.pop_front(), Some(0));
        assert_eq!(list.pop_front(), None);
        assert_eq!(list.len(), 0);
    }

    #[test]
    fn linked_list_iter_mut() {
        let mut list: LinkedList<u32, M_DEVBUF> = LinkedList::new();
        assert!(list.is_empty());
        for i in 0..3 {
            list.push_back(i, M_WAITOK);
        }
        for x in list.iter_mut() {
            *x *= 10;
        }
        *list.front_mut().unwrap() += 1;
        *list.back_mut().unwrap() += 2;
        assert_eq!(list.iter().copied().sum::<u32>(), 33);
        list.clear();
        assert!(list.is_empty());
        list.push_back(7, M_WAITOK);
    }

    #[test]
    fn linked_list() {
        let mut list: LinkedList<u32, M_DEVBUF> = LinkedList::new();
        list.push_back(1u32, M_WAITOK);
        list.push_back(2u32, M_WAITOK);
        list.push_back(3u32, M_WAITOK);
        assert_eq!(list.len(), 3);
        list.retain(|x| *x < 2);
        assert_eq!(list.len(), 1);
    }
}
