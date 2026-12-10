#![no_std]

use core::cmp::min;
use core::ffi::CStr;
use kpi::bindings::{MAKEDEV_WAITOK, MAKEDEV_CHECKNAME, UID_ROOT, GID_WHEEL};
use kpi::prelude::*;
use kpi::define_module;
use kpi::module::Module;
use kpi::{define_cdev, define_pinned_struct};
use core::ffi::c_void;
use kpi::ffi::{ArrayCString, Softc, Ptr, PtrSlot};
use kpi::proc::Thread;
use kpi::cdev::{CDevSw, MakeDevArgs, Uio};
use kpi::boxed::LinkedList;
use kpi::sync::sx::SxLock;
use kpi::vec::Vec;


/*
 * cmd_runner.ko is a multi-purpose kernel module so developers can easily try out rust.
 *
 * Loading it creates /dev/cmd_runner which you can write to with `echo $SOME_CMD > /dev/cmd_runner`
 * or `printf` from a shell. It supports the commands listed below. See d_write to add new commands.
 *
 * "greet" - prints "hello" and the session login name
 * "panic" - triggers a kernel panic
 * "echo XYZ" - writes XYZ to a ring buffer in the softc. `cat /dev/cmd_runner` dumps out what was
 *              written since the last read.
 * "cdev create ABC" - creates a new char device named /dev/ABC. It behaves like another cmd runner
 *                     with its own softc
 * "cdev destroy ABC" - destroys the char device /dev/ABC and cleans up its kernel memory. It must
 *                      be an immediate child of the target cmd runner device, not a grandchild, the
 *                      root /dev/cmd_runner or an unrelated device.
 * "my artisanally crafted cmd" - does nothing. Left as an exercise for the reader
 */


// Totally arbitrary value. The only constraint is [u8; MAX_CMD_LEN] must fit on the stack since
// uiomove_write uses that as a bounce buffer.That could be changed to a Vec to support larger
// commands.
const MAX_CMD_LEN: usize = 64;

// Must be a power of 2 for the ring buffer math to work
const ECHO_BUFFER_LEN: usize = 64;

#[derive(Debug)]
struct CmdRunnerEchoState {
    buf: Vec<u8, M_DEVBUF>,
    read_idx: usize,
    write_idx: usize,
}

impl CmdRunnerEchoState {
    fn ring_buf_len(&self) -> usize {
        self.write_idx.wrapping_sub(self.read_idx)
    }
    fn is_empty(&self) -> bool {
        self.ring_buf_len() == 0
    }
    fn is_full(&self) -> bool {
        self.ring_buf_len() == ECHO_BUFFER_LEN
    }
}

#[derive(Debug)]
struct CmdRunnerChildren {
    list: Vec<Ptr<Softc<CmdRunnerSoftc>>>,
}

impl Drop for CmdRunnerChildren {
    fn drop(&mut self) {
        // Take each child's sc pointer and call destroy_dev with it. This decrements the child's softc refcount
        while let Some(child_sc_ptr) = self.list.pop() {
            // destroy_dev takes ownership of child_sc_ptr (and destroys the cdev) so we need to
            // grab the cdev name and copy it to the stack before calling it.
            let name = child_sc_ptr.cdev().name().expect("cdev->si_name was not NULL terminated");
            let name_copy = ArrayCString::from_c_str(name);
            // We can't bubble up an error from here so instead of panicking use `let _ = ` to
            // intentionally ignore the error. The best we can do is just print it and move on here.
            let _ = destroy_dev(child_sc_ptr).inspect_err(|e| {
                println!("cmd runner: failed to destroy cdev {name_copy:?} {e:?}");
            });
        }
    }
}

define_pinned_struct! {
    #[derive(Debug)]
    pub struct CmdRunnerSoftc {
        echo_state: SxLock<CmdRunnerEchoState>,
        cdev_children: SxLock<CmdRunnerChildren>,
    }
}

impl CDevSw for CmdRunnerDev {
    type Softc = CmdRunnerSoftc;

    fn d_open(sc: &Softc<CmdRunnerSoftc>, fflag: i32, devtype: i32, td: &Thread) -> Result<()> {
        Ok(())
    }
    fn d_write(sc: &Softc<CmdRunnerSoftc>, uio: &Uio, ioflag: i32) -> Result<()> {
        // If there's no residual io data left to be transferred then bail out early
        if uio.uio_resid() == 0 {
            return Ok(());
        }
        if uio.uio_resid() > MAX_CMD_LEN {
            println!("cmd runner: commands must be smaller than {MAX_CMD_LEN} bytes");
            return Err(EINVAL);
        }
        let mut buf = [0; MAX_CMD_LEN];
        uiomove_write(&mut buf, uio).inspect_err(|e| {
            println!("cmd runner: uiomove failed with {e:?}");
        })?;
        // we could work with `buf` as a [u8; 64], but we want to ignore everything after the NULL
        // terminator added by echo or printf so turn it into a &CStr to ignore the trailing part
        let cmd = CStr::from_bytes_until_nul(&buf).map_err(|_| {
            println!("cmd runner: received command without NULL terminator");
            EINVAL
        })?;
        println!("cmd runner: received command {cmd:?}");
        // turn the &CStr back into a &[u8] with just the contents of buf before the NULL terminator
        let mut cmd_bytes = cmd.to_bytes();
        // echo adds a trailing newline so strip it if it exists. printf does not which is why this
        // is conditional
        if let Some(b'\n') = cmd_bytes.last() {
            cmd_bytes = &cmd_bytes[..cmd_bytes.len() - 1];
        }
        // cmd_bytes is a &[u8] pointing to `buf` on the stack, but with a length shorter than 64
        match cmd_bytes {
            b"greet" => {
                // print the session login by traversing this chain of pointers
                //     uio -> thread -> proc -> pgrp -> session
                // These structs and their field's locking rules are defined in sys/proc.h. The
                // methods below (mostly defined in kpi/src/proc.rs) guarantee the locking rules are
                // followed.

                // Borrow &uio->uio_td to get a &Thread and assert it's not NULL. devfs_write_f
                // deferences its td arg and KASSERTs uio->uio_td == td before calling d_write so
                // this shouldn't be NULL.
                let td = uio.thread().expect("found NULL uio_td field");
                // Borrow &td->td_proc to get a &Proc. td_proc is set once so no lock is needed
                let proc = td.proc();
                // proc->p_pgrp is protected by the proc's mtx so we have to call PROC_LOCK.
                // The pgrp method only exists on the ProcLockGuard this returns guaranteeing it's
                // only accessed with the lock held.
                let proc_guard = PROC_LOCK(proc);
                // Borrow &proc->p_pgrp to get a &Pgrp and assert it's not NULL. The process is
                // running a syscall so it better have a process group.
                let pgrp = proc_guard.pgrp().expect("found NULL p_pgrp field");
                // Borrow &pgrp->pg_session to get a &Session. The field is const until freeing so
                // no lock is needed.
                let sess = pgrp.session();
                // sess->s_login is protected by the session's mtx so we have to call SESS_LOCK.
                // The login method only exists on the SessionLockGuard this returns guaranteeing
                // it's only accessed with the lock held.
                let sess_guard = SESS_LOCK(sess);
                // Borrow &sess->s_login to get a &CStr and assert it's NULL-terminated. This is the
                // memory in the session struct so we can't drop the locks for the lifetime of the
                // &CStr. If we needed to drop the locks at this point we could use
                // ArrayCString::from_c_str to copy it into a small buffer on the stack then release
                // the locks with SESS_UNLOCK and PROC_UNLOCK.
                let login = sess_guard.login().expect("no NULL terminator");
                println!("cmd runner: hello {login:?}");
                // Explicitly drop the guards to make it clear where the locks being released.
                // Letting them go out of scope does the same. To intentionally leave them locked
                // after the scope ends call forget(lock_guard);.
                SESS_UNLOCK(sess_guard);
                PROC_UNLOCK(proc_guard);
            },
            b"panic" => panic!("uh oh you triggered a kernel panic"),
            b"my artisanally crafted cmd" => {
                // new commands to test out rust can be added like this. If you need state to
                // survive between d_write calls store it in the softc like usual. commands that are
                // not fixed strings can be added in the other_cmd => { ... } branch.
                println!("cmd runner: this does nothing yet");
            },
            other_cmd => {
                if let Some(cmd_suffix) = other_cmd.strip_prefix(b"echo ") {
                    // just append the cmd_suffix bytes to the echo buffer in the softc
                    let mut state = sx_xlock(&sc.echo_state);
                    if state.is_full() {
                        println!("cmd runner: no space in echo ring buffer");
                        // state guard goes out of scope and releases the echo_state lock
                        return Ok(());
                    }
                    let copy_len = min(cmd_suffix.len(), ECHO_BUFFER_LEN - state.ring_buf_len());
                    let start = state.write_idx % ECHO_BUFFER_LEN;
                    let len = min(copy_len, ECHO_BUFFER_LEN - start);
                    let wrap_around_len = copy_len - len;

                    state.buf[start..start + len].copy_from_slice(&cmd_suffix[..len]);
                    state.buf[..wrap_around_len].copy_from_slice(&cmd_suffix[len..copy_len]);

                    state.write_idx = state.write_idx.wrapping_add(copy_len);
                    println!("cmd runner: wrote {copy_len} bytes to ring buffer");

                    // state guard goes out of scope and releases the echo_state lock
                    return Ok(())
                }
                if let Some(cmd_suffix) = other_cmd.strip_prefix(b"cdev create ") {
                    // The command suffix is the cdev name which has to be a &CStr because of
                    // make_dev_s, but cmd_suffix is the non-NULL, non-newline part of buf so
                    // CStr::from_bytes_* will fail. Instead we create a small copy on the stack
                    // using ArrayCString to add the NULL terminator.
                    let name = ArrayCString::from_bytes(cmd_suffix);
                    println!("cmd runner: creating a char device {:?}", name.as_c_str());
                    // This creates another instance of the cmd runner char device and returns a
                    // pointer to its softc. We need to store the pointer somewhere to allow
                    // destroying it later so we store this pointer in its parent softc.
                    let child_sc_ptr = create_cdev(name.as_c_str())?;
                    // Grab the lock and immediately grab a mutable reference to the list field.
                    // The lock gets released when children goes out of scope
                    let mut children = &mut sx_xlock(&sc.cdev_children).list;
                    if children.len() == children.capacity() {
                        // I have no idea how much memory is appropriate to reserve ahead of time so
                        // just do it one at a time. This is usually not a good pattern to copy.
                        children.try_reserve(1, M_WAITOK).inspect_err(|e| {
                            println!("cmd runner: failed to allocate space {e}");
                        })?;
                    }
                    // We just reserved space so this shouldn't fail
                    children.push_within_capacity(child_sc_ptr).expect("no space in Vec");
                    return Ok(())
                }
                if let Some(cmd_suffix) = other_cmd.strip_prefix(b"cdev destroy ") {
                    // Creates a copy of the cdev name on the stack like the "cdev create" branch
                    let name = ArrayCString::from_bytes(cmd_suffix);
                    let mut children = &mut sx_xlock(&sc.cdev_children).list;
                    let mut remove_idx = None;
                    for (idx, c) in children.iter().enumerate() {
                        let c_name = c.cdev().name().expect("cdev->si_name was not NULL terminated");
                        if c_name == name.as_c_str() {
                            remove_idx = Some(idx);
                            break;
                        }
                    }
                    match remove_idx {
                        Some(idx) => {
                            // Decreases Vec length but not capacity to avoid a reallocation when
                            // creating another cdev
                            let child_sc_ptr = children.swap_remove(idx);
                            // This will drop the child softc and Drop for CmdRunnerChildren will
                            // drop the grandchildren.
                            destroy_dev(child_sc_ptr).inspect_err(|e| {
                                println!("cmd runner: failed to destroy device");
                            })?;
                        },
                        None => {
                            let parent_name = sc.cdev().name().expect("parent cdev->si_name was not NULL terminated");
                            println!("cmd runner: could not find child device with name {name:?} under parent {parent_name:?}");
                        },
                    }
                    return Ok(())
                }
                println!("cmd runner: unknown command {cmd_bytes:?}");
            },
        }
        Ok(())
    }
    fn d_read(sc: &Softc<CmdRunnerSoftc>, uio: &Uio, ioflag: i32) -> Result<()> {
        // read out the contents of the echo buffer
        let uio_len = uio.uio_resid();
        // If there's no residual io data left to be transferred then bail out early
        if uio_len == 0 {
            return Ok(());
        }
        let mut state = sx_xlock(&sc.echo_state);
        if state.is_empty() {
            // state guard goes out of scope and releases the echo_state lock
            return Ok(());
        }
        let copy_len = min(uio_len, state.ring_buf_len());
        let start = state.read_idx % ECHO_BUFFER_LEN;
        let len = min(copy_len, ECHO_BUFFER_LEN - start);
        let wrap_around_len = copy_len - len;

        // Unlike the echo write path here we don't use a bounce buffer
        uiomove_read(&state.buf[start..start + len], uio).inspect_err(|e| {
            println!("cmd runner: uiomove failed with {e:?}");
        })?;
        uiomove_read(&state.buf[..wrap_around_len], uio).inspect_err(|e| {
            println!("cmd runner: uiomove failed with {e:?}");
        })?;

        state.read_idx = state.read_idx.wrapping_add(copy_len);
        println!("cmd runner: read {copy_len} bytes from ring buffer");

        Ok(())
    }
    fn d_close(sc: &Softc<CmdRunnerSoftc>, fflag: i32, devtype: i32, td: &Thread) -> Result<()> {
        Ok(())
    }
}

define_cdev! {
    static cmd_runner_cdevsw: CmdRunnerDev = {
        d_name: c"cmd_runner",
        d_open: cmd_runner_open,
        d_write: cmd_runner_write,
        d_read: cmd_runner_read,
        d_close: cmd_runner_close,
    }
}

static CMD_RUNNER_DEV: PtrSlot<Softc<CmdRunnerSoftc>> = PtrSlot::new();

fn create_cdev(dev_name: &CStr) -> Result<Ptr<Softc<CmdRunnerSoftc>>> {
    let sc = CmdRunnerSoftc {
        echo_state: SxLock::new(CmdRunnerEchoState {
            buf: Vec::fill_with_capacity(0, ECHO_BUFFER_LEN, M_DEVBUF, M_WAITOK),
            read_idx: 0,
            write_idx: 0,
        }),
        cdev_children: SxLock::new(CmdRunnerChildren {
            list: Vec::new(),
        }),
    };
    // Creates a Ptr<Softc<CmdRunnerSoftc>> with refcount of 1. If we need more copies we can call
    // `sc_ptr.acquire_ptr()` to increment the refcount and get a new Ptr.
    let sc_ptr = Softc::alloc(sc, M_DEVBUF, M_WAITOK);
    sx_init(sc_ptr.pin_field().echo_state, c"echost");
    sx_init(sc_ptr.pin_field().cdev_children, c"cdevch");

    // This function returns a MakeDevArgs struct with a private Ptr field for the softc. The
    // refcount is still 1, but the Ptr is now owned by this temporary MakeDevArgs. When we call
    // make_dev_s we'll get it back for bookkeeping.
    let mut args = make_dev_args_init(sc_ptr, &cmd_runner_cdevsw);
    args.name = Some(dev_name);
    args.flags = MAKEDEV_CHECKNAME | MAKEDEV_WAITOK;
    args.uid = UID_ROOT;
    args.gid = GID_WHEEL;
    args.mode = 0o666;
    // C has to hold on to a softc pointer (cdev->si_drv1) so this increments the Ptr refcount to 2.
    // It also returns a Ptr we need to stash somewhere to be able to call destroy_dev at the end.
    // If we don't store the Ptr we get back, the refcount will drop to 1. This keeps the softc
    // alive so C can safely call cdev methods, but also means we'd need to get another Ptr to call
    // destroy_dev later.
    make_dev_s(args).inspect_err(|e| {
        println!("cmd runner: failed to make device {e:?}");
    })
}

struct CmdRunnerMod;

impl Module for CmdRunnerMod {
    fn on_load(data: *mut c_void) -> Result<()> {
        let sc_ptr = create_cdev(c"cmd_runner")?;
        // store the softc Ptr in a static variable to call destroy_dev at unload time
        CMD_RUNNER_DEV.swap(sc_ptr);
        println!("cmd runner: loaded the module");
        Ok(())
    }
    fn on_unload(data: *mut c_void) -> Result<()> {
        // loading the module should've store a softc Ptr in the CMD_RUNNER_DEV pointer slot so take
        // it out and assert it wasn't empty.
        let sc_ptr = CMD_RUNNER_DEV.take().expect("cmd runner: found CMD_RUNNER_DEV slot empty");
        // Takes ownership of the softc Ptr and decrements the refcount by 2 before it returns. One
        // is for the Ptr arg that was passed in and another time for the refcount representing the
        // cdev->si_drv1 that C can access.
        destroy_dev(sc_ptr).inspect_err(|e| {
            println!("cmd runner: failed to destroy cdev");
        })?;
        println!("cmd runner: unloaded the module");
        Ok(())
    }
}


define_module!(CmdRunnerMod, cmd_runner_modevent);
