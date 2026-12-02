# Module makefiles include this in place of <bsd.kmod.mk>. The rust objects are linked into the
# module through BLOB_OBJS so kmod.mk does not need to be patched. A kmod.mk with the
# rust_mk_integration.diff hunk applied includes this file again; that second inclusion does nothing.
.if !defined(__KLD_SHARED)

# kmod.mk expands BLOB_OBJS in the link dependency while it's parsed so these must be set before
# including it. They match RUSTROOT_A and BINDGEN_GENERATED_SRC in kern.rust.mk.
_RUST_KMOD_OBJS=	rustroot.a bindgen_inlines.o
BLOB_OBJS+=	${_RUST_KMOD_OBJS}

.include <bsd.kmod.mk>

# Override variables that are kernel-specific. These must be set before including kern.rust.mk.
RUST_MAKEFILE=	${SRCTOP}/sys/rust/kmod.rust.mk

.for _rs in ${RUST_SRCS}
RLIBS+=	lib${_rs:R}.rlib

# kern.rust.mk adds ${RUST_DEFAULT_DEP} to everything in RLIBS
lib${_rs:R}.rlib: ${_rs} ${RUST_MAKEFILE}
	${NORMAL_R}
.endfor

.include "${SYSDIR}/rust/kern.rust.mk"

# RUST_OBJS is how the kernel build links the rust objects. Modules use BLOB_OBJS instead, and an
# empty RUST_OBJS keeps a patched kmod.mk from linking them a second time through OBJS.
RUST_OBJS=

_RUST_LOCAL_FILES=	${RLIBS} ${_RUST_KMOD_OBJS} ${RUSTROOT_RS} ${BINDINGS_RS} \
	${BINDGEN_GENERATED_SRC} ${BINDGEN_DEPS} ${RUST_KPI}
# Don't let `make clean` in a module remove the kernel build's sysroot
.if !defined(KERNBUILDDIR)
_RUST_LOCAL_FILES+=	${RUST_CORE} ${RUST_FAKE_BUILTINS}
.endif

.NOPATH: ${_RUST_LOCAL_FILES}

CLEANFILES+=	${_RUST_LOCAL_FILES}

.endif
