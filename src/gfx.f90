! gfx.f90 - the framebuffer and drawing primitives.
! Everything on screen is drawn into fb by Fortran; JavaScript only copies fb to a canvas.
module gfx
  use iso_c_binding, only: c_int32_t
  implicit none

  integer, parameter :: SW = 800, SH = 600
  ! Pixels are stored as little-endian RGBA (what a canvas ImageData expects):
  ! value = R + G*256 + B*65536 + A*2^24, with A = 255 for every opaque colour.
  integer, parameter :: OPQ = -16777216

  integer(c_int32_t), target :: fb(0:SW*SH-1)
  integer :: clx0 = 0, cly0 = 0, clx1 = SW - 1, cly1 = SH - 1

  ! The classic 16-colour palette plus the Win95 3D-object greys.
  integer, parameter :: C_BLACK   = OPQ
  integer, parameter :: C_WHITE   = 255 + 255*256 + 255*65536 + OPQ
  integer, parameter :: C_FACE    = 192 + 192*256 + 192*65536 + OPQ
  integer, parameter :: C_LIGHT   = 223 + 223*256 + 223*65536 + OPQ
  integer, parameter :: C_SHADOW  = 128 + 128*256 + 128*65536 + OPQ
  integer, parameter :: C_NAVY    = 128*65536 + OPQ
  integer, parameter :: C_BLUE    = 255*65536 + OPQ
  integer, parameter :: C_TEAL    = 128*256 + 128*65536 + OPQ
  integer, parameter :: C_CYAN    = 255*256 + 255*65536 + OPQ
  integer, parameter :: C_TIP     = 255 + 255*256 + 225*65536 + OPQ
  integer, parameter :: C_GREEN   = 255*256 + OPQ
  integer, parameter :: C_DKGREEN = 128*256 + OPQ
  integer, parameter :: C_YELLOW  = 255 + 255*256 + OPQ
  integer, parameter :: C_OLIVE   = 128 + 128*256 + OPQ
  integer, parameter :: C_RED     = 255 + OPQ
  integer, parameter :: C_MAROON  = 128 + OPQ
  integer, parameter :: C_ORANGE  = 255 + 160*256 + OPQ
  integer, parameter :: C_PURPLE  = 128 + 128*65536 + OPQ
  integer, parameter :: C_MAGENTA = 255 + 255*65536 + OPQ
  integer, parameter :: C_BROWN   = 128 + 64*256 + OPQ
  integer, parameter :: C_NONE    = 0   ! transparent, only used by pixel art

contains

  pure integer function rgb(r, g, b)
    integer, intent(in) :: r, g, b
    rgb = max(0, min(255, r)) + max(0, min(255, g))*256 + max(0, min(255, b))*65536 + OPQ
  end function

  pure integer function red_of(c)
    integer, intent(in) :: c
    red_of = iand(c, 255)
  end function

  pure integer function green_of(c)
    integer, intent(in) :: c
    green_of = iand(ishft(c, -8), 255)
  end function

  pure integer function blue_of(c)
    integer, intent(in) :: c
    blue_of = iand(ishft(c, -16), 255)
  end function

  ! Mix two colours, t = 0 gives c1, t = 256 gives c2.
  pure integer function blend(c1, c2, t)
    integer, intent(in) :: c1, c2, t
    integer :: u, s
    u = max(0, min(256, t))
    s = 256 - u
    blend = rgb((red_of(c1)*s + red_of(c2)*u)/256, (green_of(c1)*s + green_of(c2)*u)/256, &
                (blue_of(c1)*s + blue_of(c2)*u)/256)
  end function

  ! Add (or subtract) a brightness offset to all channels.
  pure integer function shade_col(c, d)
    integer, intent(in) :: c, d
    shade_col = rgb(red_of(c) + d, green_of(c) + d, blue_of(c) + d)
  end function

  subroutine clip_set(x, y, w, h)
    integer, intent(in) :: x, y, w, h
    clx0 = max(0, x)
    cly0 = max(0, y)
    clx1 = min(SW - 1, x + w - 1)
    cly1 = min(SH - 1, y + h - 1)
  end subroutine

  subroutine clip_reset()
    clx0 = 0
    cly0 = 0
    clx1 = SW - 1
    cly1 = SH - 1
  end subroutine

  subroutine pset(x, y, c)
    integer, intent(in) :: x, y, c
    if (x < clx0 .or. x > clx1 .or. y < cly0 .or. y > cly1) return
    fb(y*SW + x) = c
  end subroutine

  integer function pget(x, y)
    integer, intent(in) :: x, y
    if (x < 0 .or. x >= SW .or. y < 0 .or. y >= SH) then
      pget = C_BLACK
    else
      pget = fb(y*SW + x)
    end if
  end function

  subroutine fill(x, y, w, h, c)
    integer, intent(in) :: x, y, w, h, c
    integer :: x0, x1, y0, y1, i, j, base
    x0 = max(x, clx0)
    x1 = min(x + w - 1, clx1)
    y0 = max(y, cly0)
    y1 = min(y + h - 1, cly1)
    do j = y0, y1
      base = j*SW
      do i = x0, x1
        fb(base + i) = c
      end do
    end do
  end subroutine

  subroutine hline(x, y, w, c)
    integer, intent(in) :: x, y, w, c
    call fill(x, y, w, 1, c)
  end subroutine

  subroutine vline(x, y, h, c)
    integer, intent(in) :: x, y, h, c
    call fill(x, y, 1, h, c)
  end subroutine

  subroutine rect(x, y, w, h, c)
    integer, intent(in) :: x, y, w, h, c
    call hline(x, y, w, c)
    call hline(x, y + h - 1, w, c)
    call vline(x, y, h, c)
    call vline(x + w - 1, y, h, c)
  end subroutine

  ! Dotted focus rectangle, as drawn around the focused control in Win95.
  subroutine dotrect(x, y, w, h, c)
    integer, intent(in) :: x, y, w, h, c
    integer :: i
    do i = 0, w - 1, 2
      call pset(x + i, y, c)
      call pset(x + i, y + h - 1, c)
    end do
    do i = 0, h - 1, 2
      call pset(x, y + i, c)
      call pset(x + w - 1, y + i, c)
    end do
  end subroutine

  ! 50% checkerboard, used for pressed toggle buttons and scrollbar tracks.
  subroutine checker(x, y, w, h, c1, c2)
    integer, intent(in) :: x, y, w, h, c1, c2
    integer :: i, j
    do j = y, y + h - 1
      do i = x, x + w - 1
        if (mod(i + j, 2) == 0) then
          call pset(i, j, c1)
        else
          call pset(i, j, c2)
        end if
      end do
    end do
  end subroutine

  subroutine line(x0, y0, x1, y1, c)
    integer, intent(in) :: x0, y0, x1, y1, c
    integer :: dx, dy, sx, sy, err, e2, x, y, n
    dx = abs(x1 - x0)
    dy = -abs(y1 - y0)
    sx = 1
    if (x0 > x1) sx = -1
    sy = 1
    if (y0 > y1) sy = -1
    err = dx + dy
    x = x0
    y = y0
    do n = 0, 4000
      call pset(x, y, c)
      if (x == x1 .and. y == y1) exit
      e2 = 2*err
      if (e2 >= dy) then
        err = err + dy
        x = x + sx
      end if
      if (e2 <= dx) then
        err = err + dx
        y = y + sy
      end if
    end do
  end subroutine

  subroutine circle(cx, cy, r, c)
    integer, intent(in) :: cx, cy, r, c
    integer :: x, y, d
    if (r <= 0) then
      call pset(cx, cy, c)
      return
    end if
    x = r
    y = 0
    d = 1 - r
    do while (x >= y)
      call pset(cx + x, cy + y, c)
      call pset(cx - x, cy + y, c)
      call pset(cx + x, cy - y, c)
      call pset(cx - x, cy - y, c)
      call pset(cx + y, cy + x, c)
      call pset(cx - y, cy + x, c)
      call pset(cx + y, cy - x, c)
      call pset(cx - y, cy - x, c)
      y = y + 1
      if (d < 0) then
        d = d + 2*y + 1
      else
        x = x - 1
        d = d + 2*(y - x) + 1
      end if
    end do
  end subroutine

  ! Vertical two-colour gradient.
  subroutine vgradient(x, y, w, h, c1, c2)
    integer, intent(in) :: x, y, w, h, c1, c2
    integer :: j
    do j = 0, h - 1
      call hline(x, y + j, w, blend(c1, c2, (j*256)/max(1, h - 1)))
    end do
  end subroutine

  subroutine hgradient(x, y, w, h, c1, c2)
    integer, intent(in) :: x, y, w, h, c1, c2
    integer :: i
    do i = 0, w - 1
      call vline(x + i, y, h, blend(c1, c2, (i*256)/max(1, w - 1)))
    end do
  end subroutine

  ! Pixel-art palette: one character per pixel, '.' is transparent.
  integer function art_color(ch)
    character, intent(in) :: ch
    select case (ch)
    case ('k'); art_color = C_BLACK
    case ('w'); art_color = C_WHITE
    case ('l'); art_color = C_FACE
    case ('L'); art_color = C_LIGHT
    case ('g'); art_color = C_SHADOW
    case ('n'); art_color = C_NAVY
    case ('b'); art_color = C_BLUE
    case ('c'); art_color = C_CYAN
    case ('t'); art_color = C_TEAL
    case ('y'); art_color = C_YELLOW
    case ('Y'); art_color = C_OLIVE
    case ('r'); art_color = C_RED
    case ('R'); art_color = C_MAROON
    case ('G'); art_color = C_GREEN
    case ('d'); art_color = C_DKGREEN
    case ('o'); art_color = C_ORANGE
    case ('B'); art_color = C_BROWN
    case ('p'); art_color = C_PURPLE
    case ('m'); art_color = C_MAGENTA
    case ('s'); art_color = rgb(230, 200, 120)
    case default; art_color = C_NONE
    end select
  end function

  ! Draw pixel art given as one string of w*h characters (rows concatenated), scaled by sc.
  subroutine art(x, y, w, h, s, sc)
    integer, intent(in) :: x, y, w, h, sc
    character(len=*), intent(in) :: s
    integer :: i, j, c, k
    k = 0
    do j = 0, h - 1
      do i = 0, w - 1
        k = k + 1
        if (k > len(s)) return
        c = art_color(s(k:k))
        if (c /= C_NONE) then
          if (sc == 1) then
            call pset(x + i, y + j, c)
          else
            call fill(x + i*sc, y + j*sc, sc, sc, c)
          end if
        end if
      end do
    end do
  end subroutine

  ! Same as art, but every opaque pixel is drawn in colour c (for disabled/embossed icons).
  subroutine art_mono(x, y, w, h, s, c)
    integer, intent(in) :: x, y, w, h, c
    character(len=*), intent(in) :: s
    integer :: i, j, k
    k = 0
    do j = 0, h - 1
      do i = 0, w - 1
        k = k + 1
        if (k > len(s)) return
        if (s(k:k) /= '.') call pset(x + i, y + j, c)
      end do
    end do
  end subroutine

end module gfx
