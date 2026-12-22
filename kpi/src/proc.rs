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

use crate::bindings::{MAXCOMLEN, pgrp, pid_t, proc, session, ucred};
use crate::ffi::{Ptr, Refcounted};
use crate::prelude::*;
use core::ffi::{CStr, c_char};
use core::ptr::NonNull;
use core::slice::from_raw_parts;

define_wrapper_type!(CurThread, thread);
define_wrapper_type!(CurProc, proc);

define_wrapper_type!(Thread, thread);
define_wrapper_type!(Proc, proc);

define_wrapper_type!(Ucred, ucred);

define_wrapper_type!(Pgrp, pgrp);
define_wrapper_type!(Session, session);

impl CurThread {
    // b - created at fork, never changes
    define_getter!(td_tid, i32);

    // td_proc is set once by thread_link() before the thread is runnable or in any queue and
    // nothing reassigns it
    define_getter!(td_proc, *mut proc);

    // k - only accessed by curthread
    define_getter!(td_ucred, *mut ucred);

    pub fn ucred(&self) -> &Ucred {
        let ptr = self.td_ucred();
        unsafe { ptr.cast::<Ucred>().as_ref().unwrap() }
    }

    pub fn proc(&self) -> &CurProc {
        let ptr = self.td_proc();
        unsafe { ptr.cast::<CurProc>().as_ref().unwrap() }
    }

    pub fn as_thread(&self) -> &Thread {
        let ptr = self.as_ptr();
        unsafe { ptr.cast::<Thread>().as_ref().unwrap() }
    }
}

impl Thread {
    // b - created at fork, never changes
    define_getter!(td_tid, i32);

    // td_proc is set once by thread_link() before the thread is runnable or in any queue and
    // nothing reassigns it
    define_getter!(td_proc, *mut proc);

    pub fn proc(&self) -> &Proc {
        let ptr = self.td_proc();
        unsafe { ptr.cast::<Proc>().as_ref().unwrap() }
    }
}

impl CurProc {
    // x - created at fork, only changes during single threading in exec
    define_getter!(p_comm, [c_char; MAXCOMLEN as usize + 1]);

    // b - created at fork, never changes
    define_getter!(p_pid, i32);

    pub fn as_proc(&self) -> &Proc {
        let ptr = self.as_ptr();
        unsafe { ptr.cast::<Proc>().as_ref().unwrap() }
    }
}

impl Proc {
    // b - created at fork, never changes
    define_getter!(p_pid, i32);
}

impl Ucred {
    define_getter!(cr_uid, u32);
    define_getter!(cr_ruid, u32);
    define_getter!(cr_svuid, u32);
    define_getter!(cr_gid, u32);
    define_getter!(cr_rgid, u32);
    define_getter!(cr_svgid, u32);
}

unsafe impl Sync for Ucred {}
unsafe impl Send for Ucred {}

unsafe impl Refcounted for Ucred {
    fn acquire_ref(t: &Self) {
        unsafe { bindings::crhold(t.as_ptr()) };
    }

    unsafe fn release_ref(ptr: NonNull<Ucred>) -> bool {
        unsafe { bindings::crfree(ptr.as_ptr().cast::<ucred>()) };
        false
    }
}

pub struct ProcLockGuard<'a> {
    proc: &'a Proc,
}

impl ProcLockGuard<'_> {
    // (c + e) Pointer to process group
    // c - locked by proc mtx
    // e - locked by proctree_lock lock
    fn p_pgrp(&self) -> *mut pgrp {
        let ptr = self.proc.as_ptr();
        // SAFETY: We locked proc->p_mtx so this is fine
        unsafe { (*ptr).p_pgrp }
    }

    // Can be `None` after leavepgrp
    pub fn pgrp(&self) -> Option<&Pgrp> {
        let ptr = self.p_pgrp();
        unsafe { ptr.cast::<Pgrp>().as_ref() }
    }
}

impl Drop for ProcLockGuard<'_> {
    fn drop(&mut self) {
        let proc_ptr = self.proc.as_ptr();
        let mtx_ptr = unsafe { &raw mut (*proc_ptr).p_mtx };
        unsafe { bindings::fn_mtx_unlock(mtx_ptr) };
    }
}

impl Pgrp {
    // (c) const until freeing
    define_getter!(pg_session, *mut session);

    pub fn session(&self) -> &Session {
        let ptr = self.pg_session();
        unsafe { ptr.cast::<Session>().as_ref().unwrap() }
    }
}

impl Session {
    // (c) const until freeing
    define_getter!(s_sid, pid_t);
}

unsafe impl Refcounted for Session {
    fn acquire_ref(s: &Self) {
        unsafe { bindings::sess_hold(s.as_ptr()) };
    }
    unsafe fn release_ref(ptr: NonNull<Session>) -> bool {
        unsafe { bindings::sess_release(ptr.as_ptr().cast::<session>()) };
        false
    }
}

pub struct SessionLockGuard<'a> {
    sess: &'a Session,
}

impl SessionLockGuard<'_> {
    pub fn login_bytes(&self) -> &[u8] {
        let sess_ptr = self.sess.as_ptr();
        // This is a *mut [c_char; N] which differs on x86 vs aarch64. Let's cast to &[u8] to make
        // life easier for the caller.
        let login_ptr = unsafe { &raw mut (*sess_ptr).s_login };
        // cast from *mut [c_char; N] to u8
        let ptr = login_ptr.cast::<u8>();
        const fn array_ptr_len<T, const N: usize>(_: *mut [T; N]) -> usize {
            N
        }
        let len = array_ptr_len(login_ptr);
        unsafe { from_raw_parts(ptr, len) }
    }

    pub fn login(&self) -> Result<&CStr> {
        CStr::from_bytes_until_nul(self.login_bytes()).map_err(|_| EINVAL)
    }
}

impl Drop for SessionLockGuard<'_> {
    fn drop(&mut self) {
        let sess_ptr = self.sess.as_ptr();
        let mtx_ptr = unsafe { &raw mut (*sess_ptr).s_mtx };
        unsafe { bindings::fn_mtx_unlock(mtx_ptr) };
    }
}

#[doc(hidden)]
#[allow(non_snake_case)]
pub mod wrappers {
    use super::*;

    pub fn crhold(cred: &Ucred) -> Ptr<Ucred> {
        Ptr::from_ref(cred)
    }

    pub fn crfree(cred: Ptr<Ucred>) {
        drop(cred);
    }

    pub fn cr_cansee(cr1: &Ucred, cr2: &Ucred) -> bool {
        unsafe { bindings::cr_cansee(cr1.as_ptr(), cr2.as_ptr()) == 0 }
    }

    pub fn PROC_LOCK(proc: &Proc) -> ProcLockGuard<'_> {
        let proc_ptr = proc.as_ptr();
        let mtx_ptr = unsafe { &raw mut (*proc_ptr).p_mtx };
        unsafe { bindings::fn_mtx_lock(mtx_ptr) };
        ProcLockGuard { proc }
    }

    pub fn PROC_UNLOCK(proc_lock: ProcLockGuard) {
        drop(proc_lock);
    }

    pub fn sess_hold(sess: &Session) -> Ptr<Session> {
        Ptr::from_ref(sess)
    }

    pub fn sess_release(sess: Ptr<Session>) {
        drop(sess);
    }

    pub fn SESS_LOCK(sess: &Session) -> SessionLockGuard<'_> {
        let sess_ptr = sess.as_ptr();
        let mtx_ptr = unsafe { &raw mut (*sess_ptr).s_mtx };
        unsafe { bindings::fn_mtx_lock(mtx_ptr) };
        SessionLockGuard { sess }
    }

    pub fn SESS_UNLOCK(sess_lock: SessionLockGuard) {
        drop(sess_lock);
    }
}
