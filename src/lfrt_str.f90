! lfrt_str.f90 - string assignment for the LFortran runtime (see lfrt.f90).
! The string half lives in its own module: LFortran declares the runtime malloc itself
! whenever code needs temporaries, which must not happen in the module that defines it.
module lfrt_str
  use iso_c_binding
  use lfrt, only: rt_alloc, rt_free
  implicit none
  private

contains

  ! Copy n bytes between two addresses (memmove semantics), then pad up to total with blanks.
  subroutine rt_copy(dst, src, n, total)
    integer(c_intptr_t), intent(in) :: dst, src
    integer, intent(in) :: n, total
    integer(c_int8_t), pointer :: d(:), s(:)
    type(c_ptr) :: pd, ps
    integer :: i, shp(1)
    if (total <= 0 .or. dst == 0) return
    pd = transfer(dst, pd)
    shp(1) = total
    call c_f_pointer(pd, d, shp)
    if (n > 0 .and. src /= 0) then
      ps = transfer(src, ps)
      shp(1) = n
      call c_f_pointer(ps, s, shp)
      if (dst > src .and. dst < src + n) then
        do i = n, 1, -1
          d(i) = s(i)
        end do
      else
        do i = 1, n
          d(i) = s(i)
        end do
      end if
    end if
    do i = max(0, n) + 1, total
      d(i) = 32_c_int8_t
    end do
  end subroutine

  ! lhs = rhs for character variables. lhs is a char** and lhs_len an int64* (both by reference).
  subroutine lf_strcpy(al, lhs, lhs_len, is_alloc, is_deferred, rhs, rhs_len, kind) &
       bind(c, name="_lfortran_strcpy_alloc")
    integer(c_intptr_t), value :: al
    integer(c_intptr_t) :: lhs
    integer(c_int64_t) :: lhs_len
    logical(c_bool), value :: is_alloc, is_deferred
    integer(c_intptr_t), value :: rhs
    integer(c_int64_t), value :: rhs_len
    integer(c_int32_t), value :: kind
    integer :: n, k, cap
    k = max(1, int(kind))
    n = int(rhs_len)*k
    if (is_deferred) then
      if (lhs == 0 .or. lhs_len /= rhs_len) then
        if (lhs /= 0 .and. is_alloc) call rt_free(lhs)
        lhs = rt_alloc(n + 1)
        lhs_len = rhs_len
      end if
      call rt_copy(lhs, rhs, n, n)
    else
      if (lhs == 0) lhs = rt_alloc(int(lhs_len)*k + 1)
      cap = int(lhs_len)*k
      call rt_copy(lhs, rhs, min(n, cap), cap)
    end if
  end subroutine

end module lfrt_str
