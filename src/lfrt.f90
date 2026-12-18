! lfrt.f90 - the slice of the LFortran runtime that this program needs, written in Fortran.
! LFortran turns character assignments and concatenations into calls to a C runtime
! (malloc / free / strcpy). In the browser there is no C library, so these are provided here:
! a size-class memory allocator over a static arena, and the string copy routine.
! Only used for the WebAssembly build; gfortran brings its own runtime.
! This module must not use CHARACTER variables itself, or it would call itself.
module lfrt
  use iso_c_binding
  implicit none
  private
  public :: rt_alloc, rt_free

  integer, parameter :: ARENA_BYTES = 8*1024*1024
  integer, parameter :: NCLASS = 18            ! block sizes 16 B .. 2 MB
  integer, parameter :: MAXFREE = 4096
  integer(c_int8_t), target :: arena(ARENA_BYTES)
  integer :: top = 0                           ! bytes of the arena handed out so far
  integer :: fstack(MAXFREE, 0:NCLASS - 1)     ! freed block offsets, per size class
  integer :: ftop(0:NCLASS - 1) = 0
  integer(c_int32_t), target :: allocator_token = 1

contains

  integer function class_of(n)
    integer, intent(in) :: n
    integer :: s
    class_of = 0
    s = 16
    do while (s < n .and. class_of < NCLASS - 1)
      s = s*2
      class_of = class_of + 1
    end do
  end function

  integer(c_intptr_t) function arena_base()
    arena_base = transfer(c_loc(arena), arena_base)
  end function

  ! Returns the address of a fresh block of at least n bytes (0 if out of memory).
  integer(c_intptr_t) function rt_alloc(n)
    integer, intent(in) :: n
    integer :: k, off, bsize
    k = class_of(max(1, n))
    if (ftop(k) > 0) then
      off = fstack(ftop(k), k)
      ftop(k) = ftop(k) - 1
    else
      bsize = ishft(16, k) + 8
      if (top + bsize > ARENA_BYTES) then
        rt_alloc = 0
        return
      end if
      off = top
      top = top + bsize
    end if
    arena(off + 1) = int(k, c_int8_t)           ! 8-byte header holds the size class
    rt_alloc = arena_base() + off + 8
  end function

  subroutine rt_free(addr)
    integer(c_intptr_t), intent(in) :: addr
    integer :: off, k
    if (addr == 0) return
    off = int(addr - arena_base()) - 8
    if (off < 0 .or. off >= top) return          ! not ours
    k = arena(off + 1)
    if (k < 0 .or. k >= NCLASS) return
    if (ftop(k) < MAXFREE) then
      ftop(k) = ftop(k) + 1
      fstack(ftop(k), k) = off
    end if
  end subroutine

  function lf_get_default_allocator() result(p) bind(c, name="_lfortran_get_default_allocator")
    integer(c_intptr_t) :: p
    p = transfer(c_loc(allocator_token), p)
  end function

  function lf_malloc(al, size) result(p) bind(c, name="_lfortran_malloc_alloc")
    integer(c_intptr_t), value :: al
    integer(c_int64_t), value :: size
    type(c_ptr) :: p
    p = transfer(rt_alloc(int(size)), p)
  end function

  function lf_string_malloc(al, length) result(p) bind(c, name="_lfortran_string_malloc_alloc")
    integer(c_intptr_t), value :: al
    integer(c_int64_t), value :: length
    type(c_ptr) :: p
    p = transfer(rt_alloc(int(length) + 1), p)
  end function

  subroutine lf_free(al, ptr) bind(c, name="_lfortran_free_alloc")
    integer(c_intptr_t), value :: al, ptr
    call rt_free(ptr)
  end subroutine

end module lfrt

