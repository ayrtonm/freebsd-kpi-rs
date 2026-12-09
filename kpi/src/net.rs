/*-
 * SPDX-License-Identifier: BSD-2-Clause
 *
 * Copyright (c) 2026 Ayrton Muñoz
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

use crate::bindings::{socket, ucred, protosw, vnet};
use crate::kobj::AsRustType;
use crate::proc::Ucred;
use crate::prelude::*;
use crate::proc::Thread;
use crate::ffi::{Ptr, Refcounted};
use crate::{define_interface};
use core::cell::UnsafeCell;
use core::ffi::c_void;
use core::mem::MaybeUninit;
use core::marker::PhantomData;
use core::sync::atomic::{AtomicU16, AtomicPtr, Ordering};

pub type SockAddr = bindings::sockaddr;

#[macro_export]
macro_rules! define_sockaddr {
    (struct $addr_name:ident {
        $($field:ident: $field_ty:ty,)*
    }) => {
        #[repr(C)]
        #[derive(Debug, PartialEq, Eq, Copy, Clone)]
        struct $addr_name {
            $($field: $field_ty,)*
        }
        impl $addr_name {
            pub fn from_ref(addr: &SockAddr) -> $addr_name {
                // Assert all address fields are plain-ol-data
                $($crate::collections::assert_is_pod::<$field_ty>();)*

                // Assert there is no implicit padding
                let size_sum = 0 $( + size_of::<$field_ty>())*;
                assert!(size_sum == size_of::<$addr_name>());

                let mut offset = 0;
                let sa_data = &addr.sa_data;
                todo!("")
                //$(
                //    let $field = <$field_ty>::from_ne_bytes(sa_data[offset..offset + size_of::<$field_ty>()].try_into().unwrap());
                //    offset += size_of::<$field_ty>();
                //)*
                //Self {
                //    $($field,)*
                //}
            }
        }
    };
}

#[allow(unused_variables)]
pub trait ProtoSw {
    // Protocol control block storing state of an active connection
    type Pcb: 'static + Sync + Send;

    fn pr_attach(so: &Socket<Self::Pcb>, proto: i32, td: &Thread) -> Result<()> {
        unimplemented!()
    }
    fn pr_bind(so: &Socket<Self::Pcb>, addr: Option<&SockAddr>, td: &Thread) -> Result<()> {
        unimplemented!()
    }
    fn pr_listen(so: &Socket<Self::Pcb>, backlog: i32, td: &Thread) -> Result<()> {
        unimplemented!()
    }
    fn pr_accept(so: &Socket<Self::Pcb>, addr: Option<&SockAddr>) -> Result<()> {
        unimplemented!()
    }
    fn pr_connect(so: &Socket<Self::Pcb>, addr: Option<&SockAddr>, td: &Thread) -> Result<()> {
        unimplemented!()
    }
}

#[repr(C)]
pub struct Socket<P>(UnsafeCell<MaybeUninit<socket>>, PhantomData<P>);

impl<P> Socket<P> {
    fn as_ptr(&self) -> *mut socket {
        self.0.get().cast::<socket>()
    }
}

// sys/socketvar.h contains a comment with what locks each struct socket field. That key is used to
// define the following methods
impl<P: Refcounted> Socket<P> {
    pub fn set_pcb(&self, new_pcb: Ptr<P>) {
        let so_ptr = self.as_ptr();
        let pcb_ptr_addr = unsafe { &raw mut (*so_ptr).so_pcb };
        // Give the refcount to C
        let new_ptr = Ptr::into_raw(new_pcb).cast::<c_void>();
        let old_ptr = unsafe { AtomicPtr::from_ptr(pcb_ptr_addr).swap(new_ptr, Ordering::Relaxed) };
        if !old_ptr.is_null() {
            // Create a Ptr from the old value to drop its refcount
            unsafe { Ptr::from_raw(old_ptr.cast::<P>()) };
        }
    }

    pub fn pcb(&self) -> Option<&P> {
        let so_ptr = self.as_ptr();
        let pcb_ptr_addr = unsafe { &raw mut (*so_ptr).so_pcb };
        let pcb_ptr = unsafe { AtomicPtr::from_ptr(pcb_ptr_addr).load(Ordering::Relaxed) };
        unsafe { pcb_ptr.cast::<P>().as_ref() }
    }

    pub fn cred(&self) -> &Ucred {
        let ptr = self.so_cred();
        unsafe { ptr.cast::<Ucred>().as_ref().unwrap() }
    }

    pub fn error(&self) -> u16 {
        let so_ptr = self.as_ptr();
        let so_error_ptr = unsafe { &raw mut (*so_ptr).so_error };
        // SAFETY: field is aligned to u16 and only used in other atomic u16 accesses
        unsafe { AtomicU16::from_ptr(so_error_ptr).load(Ordering::Relaxed) }
    }

    pub fn rerror(&self) -> u16 {
        let so_ptr = self.as_ptr();
        let so_rerror_ptr = unsafe { &raw mut (*so_ptr).so_rerror };
        // SAFETY: field is aligned to u16 and only used in other atomic u16 accesses
        unsafe { AtomicU16::from_ptr(so_rerror_ptr).load(Ordering::Relaxed) }
    }

    // These are all constant after allocation, so no locking required.
    define_getter!(so_type, i16);
    define_getter!(so_cred, *mut ucred);
    define_getter!(so_vnet, *mut vnet);
    define_getter!(so_proto, *mut protosw);
}

impl<'a, P> AsRustType<'a, &'a Socket<P>> for *mut bindings::socket {
    unsafe fn as_rust_type(&'a self) -> &'a Socket<P> {
        let ptr = *self;
        unsafe { ptr.cast::<Socket<P>>().as_ref().unwrap() }
    }
}

pub struct SockLockGuard<'a, P> {
    so: &'a Socket<P>,
}

impl<'a, P> SockLockGuard<'a, P> {
    pub fn options(&mut self) -> &mut i32 {
        let so_ptr = self.so.as_ptr();
        let so_options_ptr = unsafe { &raw mut (*so_ptr).so_options };
        unsafe { so_options_ptr.as_mut().unwrap() }
    }

    pub fn state(&mut self) -> &mut i16 {
        let so_ptr = self.so.as_ptr();
        let so_state_ptr = unsafe { &raw mut (*so_ptr).so_state };
        unsafe { so_state_ptr.as_mut().unwrap() }
    }
}
impl<'a, P> Drop for SockLockGuard<'a, P> {
    fn drop(&mut self) {
        let so_ptr = self.so.as_ptr();
        let so_lock = unsafe { &raw mut (*so_ptr).so_lock };
        unsafe { bindings::fn_mtx_unlock(so_lock) };
    }
}

#[doc(hidden)]
#[allow(non_snake_case)]
pub mod wrappers {
    use super::*;

    pub fn SOCK_LOCK<'a, P>(so: &'a Socket<P>) -> SockLockGuard<'a, P> {
        let so_ptr = so.as_ptr();
        let so_lock = unsafe { &raw mut (*so_ptr).so_lock };
        unsafe { bindings::fn_mtx_lock(so_lock) };
        SockLockGuard { so }
    }

    pub fn SOCK_UNLOCK<'a, P>(sock_lock: SockLockGuard<'a, P>) {
        drop(sock_lock)
    }
}

#[macro_export]
macro_rules! define_protosw {
    (
        static $sw_name:ident: $sw_ty:ident = {
            pr_type: $sock_ty:expr,
            pr_protocol: $sock_protocol:expr,
            pr_flags: $sock_flags:expr,
            $($trait_fn:ident: $unmangled_name:ident,)*
        }
    ) => {
        #[repr(C)]
        pub struct $sw_ty(core::cell::UnsafeCell<$crate::bindings::protosw>);
        unsafe impl Sync for $sw_ty {}

        #[unsafe(no_mangle)]
        static $sw_name: $sw_ty = $sw_ty(core::cell::UnsafeCell::new({
            use core::mem::MaybeUninit;
            let mut res: $crate::bindings::protosw = unsafe { MaybeUninit::zeroed().assume_init() };
            res.pr_type = $sock_ty;
            res.pr_protocol = $sock_protocol;
            res.pr_flags = $sock_flags;
            $(res.$trait_fn = Some($unmangled_name);)*
            res
        }));
        $($crate::$trait_fn!($sw_ty $unmangled_name);)*
    };
}

define_interface! {
    in ProtoSw
    unsafe fn pr_attach(so: *mut bindings::socket, proto: i32, td: *mut bindings::thread) -> core::ffi::c_int;
    unsafe fn pr_bind(so: *mut bindings::socket, addr: *mut bindings::sockaddr, td: *mut bindings::thread) -> core::ffi::c_int;
    unsafe fn pr_listen(so: *mut bindings::socket, backlog: i32, td: *mut bindings::thread) -> core::ffi::c_int;
    unsafe fn pr_accept(so: *mut bindings::socket, addr: *mut bindings::sockaddr) -> core::ffi::c_int;
    unsafe fn pr_connect(so: *mut bindings::socket, addr: *mut bindings::sockaddr, td: *mut bindings::thread) -> core::ffi::c_int;
}
