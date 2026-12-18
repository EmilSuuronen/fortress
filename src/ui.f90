! ui.f90 - an immediate-mode Windows 95 style widget toolkit, drawn pixel by pixel.
! Windows, title bars, buttons, check boxes, radio buttons, track bars, menus and tooltips.
module ui
  use gfx
  use font
  use icons
  implicit none

  ! ---- input for the current frame ------------------------------------------
  integer :: mx = 0, my = 0, pmx = 0, pmy = 0, wheel = 0, now_ms = 0
  logical :: ldown = .false., lpress = .false., lrelease = .false.
  logical :: rdown = .false., rpress = .false., pldown = .false., prdown = .false.
  logical :: dblclick = .false.
  integer :: last_click_ms = -10000, last_click_x = -100, last_click_y = -100
  integer :: keyq(32), nkeys = 0

  ! ---- interaction state ---------------------------------------------------
  integer, parameter :: TASKBAR = 99
  integer :: hot_win = 0          ! window under the mouse that accepts input (0 desktop, -1 nothing)
  integer :: cur_win = 0          ! window currently being drawn
  integer :: active_id = 0        ! widget held down with the mouse
  integer :: hover_id = 0, hover_since = 0
  logical :: hover_seen = .false.
  logical :: mouse_taken = .false.
  character(len=96) :: tip_text = ' '
  logical :: tip_show = .false.

  ! ---- windows -----------------------------------------------------------------
  integer, parameter :: MAXW = 10
  integer :: wx(MAXW) = 0, wy(MAXW) = 0, ww(MAXW) = 100, wh(MAXW) = 100
  logical :: wopen(MAXW) = .false., wmin(MAXW) = .false., wcanmin(MAXW) = .true.
  character(len=40) :: wtitle(MAXW) = ' '
  integer :: zord(MAXW) = 0, nz = 0
  integer :: focus_win = 0, drag_win = 0, drag_dx = 0, drag_dy = 0, modal_win = 0

  ! ---- popup menus -------------------------------------------------------------
  integer, parameter :: MAXMI = 24
  integer :: mi_n = 0
  character(len=32) :: mi_lab(MAXMI)
  character(len=12) :: mi_key(MAXMI)
  integer :: mi_act(MAXMI), mi_icon(MAXMI)
  logical :: mi_chk(MAXMI), mi_dis(MAXMI)
  integer :: menu_open = 0                         ! which menu is showing, 0 = none
  integer :: pop_x = 0, pop_y = 0, pop_w = 0, pop_h = 0
  integer :: anc_x = 0, anc_y = 0, anc_w = 0, anc_h = 0   ! the button that opened it

  ! ---- bevel styles ------------------------------------------------------------
  integer, parameter :: BV_WINDOW = 1, BV_BUTTON = 2, BV_PRESSED = 3, BV_FIELD = 4, &
       BV_THIN_IN = 5, BV_THIN_OUT = 6, BV_DEFAULT = 7

contains

  ! ============================================================== frame
  subroutine ui_begin_frame(x, y, buttons, wheel_delta, t)
    integer, intent(in) :: x, y, buttons, wheel_delta, t
    integer :: i, w
    pmx = mx
    pmy = my
    mx = max(0, min(SW - 1, x))
    my = max(0, min(SH - 1, y))
    ldown = iand(buttons, 1) /= 0
    rdown = iand(buttons, 2) /= 0
    lpress = ldown .and. .not. pldown
    lrelease = pldown .and. .not. ldown
    rpress = rdown .and. .not. prdown
    wheel = wheel_delta
    now_ms = t
    mouse_taken = .false.
    hover_seen = .false.
    tip_show = .false.

    dblclick = .false.
    if (lpress) then
      if (t - last_click_ms < 450 .and. abs(mx - last_click_x) < 5 .and. abs(my - last_click_y) < 5) then
        dblclick = .true.
        last_click_ms = -10000
      else
        last_click_ms = t
        last_click_x = mx
        last_click_y = my
      end if
    end if

    ! Window dragging by the title bar.
    if (drag_win > 0) then
      if (ldown) then
        wx(drag_win) = max(-ww(drag_win) + 40, min(SW - 40, mx - drag_dx))
        wy(drag_win) = max(0, min(SH - 50, my - drag_dy))
      else
        drag_win = 0
      end if
    end if

    ! A click outside an open menu closes it and is swallowed, like the real thing.
    if (menu_open /= 0 .and. (lpress .or. rpress)) then
      if (.not. in_rect(pop_x, pop_y, pop_w, pop_h) .and. .not. in_rect(anc_x, anc_y, anc_w, anc_h)) then
        menu_open = 0
        mouse_taken = .true.
      end if
    end if

    ! Who gets the mouse: open menu, taskbar, then windows from top to bottom.
    hot_win = 0
    if (menu_open /= 0 .and. in_rect(pop_x, pop_y, pop_w, pop_h)) then
      hot_win = -1
    else if (my >= SH - 28) then
      hot_win = TASKBAR
    else
      do i = nz, 1, -1
        w = zord(i)
        if (.not. wopen(w) .or. wmin(w)) cycle
        if (in_rect(wx(w), wy(w), ww(w), wh(w))) then
          hot_win = w
          exit
        end if
      end do
    end if
    if (modal_win > 0 .and. hot_win /= modal_win .and. hot_win /= -1) hot_win = -1

    if (lpress .and. hot_win > 0 .and. hot_win /= TASKBAR .and. .not. mouse_taken) then
      call bring_front(hot_win)
    end if
  end subroutine

  subroutine ui_end_frame()
    if (.not. ldown) active_id = 0
    if (.not. hover_seen) hover_id = 0
    pldown = ldown
    prdown = rdown
    nkeys = 0
  end subroutine

  subroutine push_key(k)
    integer, intent(in) :: k
    if (nkeys < 32) then
      nkeys = nkeys + 1
      keyq(nkeys) = k
    end if
  end subroutine

  logical function in_rect(x, y, w, h)
    integer, intent(in) :: x, y, w, h
    in_rect = mx >= x .and. mx < x + w .and. my >= y .and. my < y + h
  end function

  ! Is the mouse over this rectangle of the window being drawn, and may it interact?
  logical function hit(x, y, w, h)
    integer, intent(in) :: x, y, w, h
    hit = (cur_win == hot_win) .and. (.not. mouse_taken) .and. in_rect(x, y, w, h)
  end function

  ! ============================================================== windows
  subroutine win_setup(w, x, y, width, height, title, open)
    integer, intent(in) :: w, x, y, width, height
    character(len=*), intent(in) :: title
    logical, intent(in) :: open
    wx(w) = x
    wy(w) = y
    ww(w) = width
    wh(w) = height
    wtitle(w) = title
    wopen(w) = open
    wmin(w) = .false.
    nz = nz + 1
    zord(nz) = w
    if (open) focus_win = w
  end subroutine

  subroutine bring_front(w)
    integer, intent(in) :: w
    integer :: i, j
    do i = 1, nz
      if (zord(i) == w) then
        do j = i, nz - 1
          zord(j) = zord(j + 1)
        end do
        zord(nz) = w
        exit
      end if
    end do
    focus_win = w
  end subroutine

  subroutine show_window(w)
    integer, intent(in) :: w
    wopen(w) = .true.
    wmin(w) = .false.
    call bring_front(w)
  end subroutine

  ! The window frame: raised border, title bar with icon, minimise and close buttons.
  ! Returns the top-left of the client area in (ox, oy). Sets the window as the current one.
  subroutine window_frame(w, icon, ox, oy)
    integer, intent(in) :: w
    character(len=*), intent(in) :: icon
    integer, intent(out) :: ox, oy
    integer :: x, y, tw, bx, title_c, text_c
    logical :: active
    cur_win = w
    x = wx(w)
    y = wy(w)
    active = (focus_win == w)
    call clip_reset()
    call fill(x, y, ww(w), wh(w), C_FACE)
    call bevel(x, y, ww(w), wh(w), BV_WINDOW)
    tw = ww(w) - 6
    if (active) then
      title_c = C_NAVY
      text_c = C_WHITE
      call hgradient(x + 3, y + 3, tw, 18, C_NAVY, rgb(16, 132, 208))
    else
      title_c = C_SHADOW
      text_c = C_FACE
      call hgradient(x + 3, y + 3, tw, 18, C_SHADOW, rgb(181, 181, 181))
    end if
    call art(x + 5, y + 4, 16, 16, icon, 1)
    call clip_set(x + 3, y + 3, tw - 40, 18)
    call text_bold(x + 24, y + 8, trim(wtitle(w)), text_c)
    call clip_reset()

    bx = x + ww(w) - 21
    if (title_button(w*10 + 1, bx, y + 5, GL_CLOSE, 8, 7)) then
      wopen(w) = .false.
      if (modal_win == w) modal_win = 0
    end if
    if (wcanmin(w)) then
      if (title_button(w*10 + 2, bx - 18, y + 5, GL_MIN, 6, 2)) wmin(w) = .true.
    end if

    ! Start dragging when the title bar is grabbed.
    if (lpress .and. hit(x + 3, y + 3, tw - 40, 18)) then
      drag_win = w
      drag_dx = mx - x
      drag_dy = my - y
    end if
    ox = x + 4
    oy = y + 23
  end subroutine

  logical function title_button(id, x, y, glyph, gw, gh)
    integer, intent(in) :: id, x, y, gw, gh
    character(len=*), intent(in) :: glyph
    logical :: down
    integer :: o
    title_button = .false.
    if (hit(x, y, 16, 14) .and. lpress) active_id = id
    down = active_id == id .and. in_rect(x, y, 16, 14)
    call fill(x, y, 16, 14, C_FACE)
    if (down) then
      call bevel(x, y, 16, 14, BV_PRESSED)
      o = 1
    else
      call bevel(x, y, 16, 14, BV_BUTTON)
      o = 0
    end if
    call art(x + (16 - gw)/2 + o, y + (14 - gh)/2 + o + mod(gh, 2), gw, gh, glyph, 1)
    if (active_id == id .and. lrelease .and. in_rect(x, y, 16, 14) .and. cur_win == hot_win) then
      title_button = .true.
      mouse_taken = .true.
    end if
  end function

  ! ============================================================== 3D borders
  subroutine bevel(x, y, w, h, style)
    integer, intent(in) :: x, y, w, h, style
    select case (style)
    case (BV_WINDOW)
      call bevel_lines(x, y, w, h, C_LIGHT, C_BLACK, C_WHITE, C_SHADOW)
    case (BV_BUTTON)
      call bevel_lines(x, y, w, h, C_WHITE, C_BLACK, C_LIGHT, C_SHADOW)
    case (BV_DEFAULT)
      call rect(x, y, w, h, C_BLACK)
      call bevel_lines(x + 1, y + 1, w - 2, h - 2, C_WHITE, C_BLACK, C_LIGHT, C_SHADOW)
    case (BV_PRESSED)
      call rect(x, y, w, h, C_BLACK)
      call rect(x + 1, y + 1, w - 2, h - 2, C_SHADOW)
    case (BV_FIELD)
      call bevel_lines(x, y, w, h, C_SHADOW, C_WHITE, C_BLACK, C_LIGHT)
    case (BV_THIN_IN)
      call hline(x, y, w, C_SHADOW)
      call vline(x, y, h, C_SHADOW)
      call hline(x, y + h - 1, w, C_WHITE)
      call vline(x + w - 1, y, h, C_WHITE)
    case (BV_THIN_OUT)
      call hline(x, y, w, C_WHITE)
      call vline(x, y, h, C_WHITE)
      call hline(x, y + h - 1, w, C_SHADOW)
      call vline(x + w - 1, y, h, C_SHADOW)
    end select
  end subroutine

  ! Two nested 1-pixel frames: outer top-left / bottom-right and inner top-left / bottom-right colours.
  subroutine bevel_lines(x, y, w, h, otl, obr, itl, ibr)
    integer, intent(in) :: x, y, w, h, otl, obr, itl, ibr
    call hline(x, y, w - 1, otl)
    call vline(x, y, h - 1, otl)
    call hline(x, y + h - 1, w, obr)
    call vline(x + w - 1, y, h, obr)
    call hline(x + 1, y + 1, w - 3, itl)
    call vline(x + 1, y + 1, h - 3, itl)
    call hline(x + 1, y + h - 2, w - 2, ibr)
    call vline(x + w - 2, y + 1, h - 2, ibr)
  end subroutine

  ! Etched line, used for separators and group boxes.
  subroutine etched_h(x, y, w)
    integer, intent(in) :: x, y, w
    call hline(x, y, w, C_SHADOW)
    call hline(x, y + 1, w, C_WHITE)
  end subroutine

  subroutine etched_v(x, y, h)
    integer, intent(in) :: x, y, h
    call vline(x, y, h, C_SHADOW)
    call vline(x + 1, y, h, C_WHITE)
  end subroutine

  subroutine groupbox(x, y, w, h, title)
    integer, intent(in) :: x, y, w, h
    character(len=*), intent(in) :: title
    call rect(x, y + 4, w - 1, h - 5, C_SHADOW)
    call rect(x + 1, y + 5, w - 1, h - 5, C_WHITE)
    call fill(x + 6, y, text_width(title) + 4, 10, C_FACE)
    call text(x + 8, y, title, C_BLACK)
  end subroutine

  ! ============================================================== widgets
  ! Push button. Returns true on the frame it is clicked (mouse released over it).
  logical function button(id, x, y, w, h, label, toggled)
    integer, intent(in) :: id, x, y, w, h
    character(len=*), intent(in) :: label
    logical, intent(in) :: toggled
    logical :: down
    integer :: o, tx
    button = .false.
    if (hit(x, y, w, h)) then
      if (lpress) active_id = id
      call note_hover(id)
    end if
    down = (active_id == id .and. in_rect(x, y, w, h)) .or. toggled
    call fill(x, y, w, h, C_FACE)
    o = 0
    if (down) then
      if (toggled .and. .not. (active_id == id)) then
        call checker(x + 2, y + 2, w - 4, h - 4, C_WHITE, C_FACE)
        call bevel(x, y, w, h, BV_FIELD)
      else
        call bevel(x, y, w, h, BV_PRESSED)
      end if
      o = 1
    else
      call bevel(x, y, w, h, BV_BUTTON)
    end if
    tx = x + (w - text_width(label))/2 + o
    call text(tx, y + (h - 9)/2 + o + 1, label, C_BLACK)
    if (focus_win == cur_win .and. active_id == id) call dotrect(x + 3, y + 3, w - 6, h - 6, C_BLACK)
    if (active_id == id .and. lrelease .and. in_rect(x, y, w, h) .and. cur_win == hot_win) then
      button = .true.
      mouse_taken = .true.
    end if
  end function

  ! Toolbar button with a 16x16 icon.
  logical function icon_button(id, x, y, icon, toggled)
    integer, intent(in) :: id, x, y
    character(len=*), intent(in) :: icon
    logical, intent(in) :: toggled
    logical :: down
    integer :: o
    icon_button = .false.
    if (hit(x, y, 24, 22)) then
      if (lpress) active_id = id
      call note_hover(id)
    end if
    down = (active_id == id .and. in_rect(x, y, 24, 22)) .or. toggled
    call fill(x, y, 24, 22, C_FACE)
    o = 0
    if (down) then
      if (toggled .and. active_id /= id) call checker(x + 1, y + 1, 22, 20, C_WHITE, C_FACE)
      call bevel(x, y, 24, 22, BV_THIN_IN)
      o = 1
    else if (hit(x, y, 24, 22)) then
      call bevel(x, y, 24, 22, BV_THIN_OUT)
    end if
    call art(x + 4 + o, y + 3 + o, 16, 16, icon, 1)
    if (active_id == id .and. lrelease .and. in_rect(x, y, 24, 22) .and. cur_win == hot_win) then
      icon_button = .true.
      mouse_taken = .true.
    end if
  end function

  ! Check box with label; flips val when clicked and returns true.
  logical function checkbox(id, x, y, label, val)
    integer, intent(in) :: id, x, y
    character(len=*), intent(in) :: label
    logical, intent(inout) :: val
    integer :: w
    checkbox = .false.
    w = 18 + text_width(label)
    if (hit(x, y, w, 13)) then
      if (lpress) active_id = id
      call note_hover(id)
    end if
    if (active_id == id .and. in_rect(x, y, w, 13)) then
      call fill(x + 2, y + 2, 9, 9, C_FACE)
    else
      call fill(x + 2, y + 2, 9, 9, C_WHITE)
    end if
    call bevel(x, y, 13, 13, BV_FIELD)
    if (val) call art(x + 3, y + 3, 7, 7, GL_CHECK, 1)
    call text(x + 18, y + 2, label, C_BLACK)
    if (active_id == id .and. lrelease .and. in_rect(x, y, w, 13) .and. cur_win == hot_win) then
      val = .not. val
      checkbox = .true.
      mouse_taken = .true.
    end if
  end function

  ! Radio button; returns true when clicked.
  logical function radio(id, x, y, label, selected)
    integer, intent(in) :: id, x, y
    character(len=*), intent(in) :: label
    logical, intent(in) :: selected
    integer :: w, bg
    radio = .false.
    w = 18 + text_width(label)
    if (hit(x, y, w, 12)) then
      if (lpress) active_id = id
      call note_hover(id)
    end if
    bg = C_WHITE
    if (active_id == id .and. in_rect(x, y, w, 12)) bg = C_FACE
    ! a 12x12 circle drawn the way Win95 does it: grey/black top-left arc, white/light bottom-right arc
    call fill(x + 2, y + 2, 8, 8, bg)
    call fill(x + 1, y + 4, 10, 4, bg)
    call fill(x + 4, y + 1, 4, 10, bg)
    call hline(x + 4, y, 4, C_SHADOW)
    call hline(x + 2, y + 1, 2, C_SHADOW)
    call hline(x + 8, y + 1, 2, C_SHADOW)
    call vline(x, y + 4, 4, C_SHADOW)
    call vline(x + 1, y + 2, 2, C_SHADOW)
    call vline(x + 1, y + 8, 2, C_SHADOW)
    call hline(x + 4, y + 1, 4, C_BLACK)
    call hline(x + 2, y + 2, 2, C_BLACK)
    call vline(x + 1, y + 4, 4, C_BLACK)
    call vline(x + 2, y + 3, 1, C_BLACK)
    call hline(x + 4, y + 11, 4, C_WHITE)
    call hline(x + 2, y + 10, 2, C_WHITE)
    call hline(x + 8, y + 10, 2, C_WHITE)
    call vline(x + 11, y + 4, 4, C_WHITE)
    call vline(x + 10, y + 2, 2, C_WHITE)
    call vline(x + 10, y + 8, 2, C_WHITE)
    call hline(x + 4, y + 10, 4, C_LIGHT)
    call vline(x + 10, y + 4, 4, C_LIGHT)
    if (selected) then
      call fill(x + 4, y + 5, 4, 2, C_BLACK)
      call fill(x + 5, y + 4, 2, 4, C_BLACK)
    end if
    call text(x + 18, y + 2, label, C_BLACK)
    if (active_id == id .and. lrelease .and. in_rect(x, y, w, 12) .and. cur_win == hot_win) then
      radio = .true.
      mouse_taken = .true.
    end if
  end function

  ! Horizontal track bar (slider). val is updated while dragging; returns true if it changed.
  logical function trackbar(id, x, y, w, val, vmin, vmax)
    integer, intent(in) :: id, x, y, w, vmin, vmax
    integer, intent(inout) :: val
    integer :: tx, nv, i, span
    trackbar = .false.
    span = max(1, vmax - vmin)
    if (hit(x, y, w, 22)) then
      if (lpress) active_id = id
      call note_hover(id)
    end if
    if (active_id == id .and. ldown) then
      nv = vmin + nint(real((mx - x - 5)*span)/real(w - 11))
      nv = max(vmin, min(vmax, nv))
      if (nv /= val) then
        val = nv
        trackbar = .true.
      end if
    end if
    ! groove
    call bevel(x, y + 8, w, 4, BV_FIELD)
    ! tick marks
    do i = 0, span
      if (span > 12 .and. mod(i, max(1, span/8)) /= 0 .and. i /= span) cycle
      call vline(x + 5 + (i*(w - 11))/span, y + 19, 3, C_BLACK)
    end do
    ! thumb: 11 x 18 with a pointed bottom
    tx = x + (val - vmin)*(w - 11)/span
    call fill(tx, y, 11, 15, C_FACE)
    call hline(tx, y, 10, C_WHITE)
    call vline(tx, y, 15, C_WHITE)
    call vline(tx + 10, y, 15, C_BLACK)
    call vline(tx + 9, y + 1, 14, C_SHADOW)
    do i = 0, 4
      call hline(tx + i + 1, y + 15 + i, 9 - 2*i, C_FACE)
      call pset(tx + i, y + 15 + i, C_WHITE)
      call pset(tx + 10 - i, y + 15 + i, C_BLACK)
      call pset(tx + 9 - i, y + 15 + i, C_SHADOW)
    end do
  end function

  ! Sunken status-bar panel with text.
  subroutine panel(x, y, w, h, label)
    integer, intent(in) :: x, y, w, h
    character(len=*), intent(in) :: label
    call bevel(x, y, w, h, BV_THIN_IN)
    call clip_set(x + 1, y + 1, w - 2, h - 2)
    call text(x + 4, y + (h - 9)/2 + 1, label, C_BLACK)
    call clip_reset()
  end subroutine

  ! ============================================================== tooltips
  subroutine note_hover(id)
    integer, intent(in) :: id
    hover_seen = .true.
    if (hover_id /= id) then
      hover_id = id
      hover_since = now_ms
    end if
  end subroutine

  ! Call right after a widget: shows a tooltip once the mouse has rested on it.
  subroutine tooltip(id, s)
    integer, intent(in) :: id
    character(len=*), intent(in) :: s
    if (hover_id == id .and. now_ms - hover_since > 550 .and. .not. ldown) then
      tip_text = s
      tip_show = .true.
    end if
  end subroutine

  subroutine draw_tooltip()
    integer :: x, y, w
    if (.not. tip_show) return
    w = text_width(trim(tip_text)) + 8
    x = min(mx + 2, SW - w - 2)
    y = my + 22
    if (y + 16 > SH - 30) y = my - 20
    call fill(x, y, w, 16, C_TIP)
    call rect(x, y, w, 16, C_BLACK)
    call text(x + 4, y + 4, trim(tip_text), C_BLACK)
  end subroutine

  ! ============================================================== menus
  subroutine menu_clear()
    mi_n = 0
  end subroutine

  subroutine menu_add(label, key, act, checked, disabled)
    character(len=*), intent(in) :: label, key
    integer, intent(in) :: act
    logical, intent(in) :: checked, disabled
    if (mi_n >= MAXMI) return
    mi_n = mi_n + 1
    mi_lab(mi_n) = label
    mi_key(mi_n) = key
    mi_act(mi_n) = act
    mi_chk(mi_n) = checked
    mi_dis(mi_n) = disabled
    mi_icon(mi_n) = 0
  end subroutine

  subroutine menu_sep()
    call menu_add("-", "", 0, .false., .false.)
  end subroutine

  subroutine menu_open_at(m, x, y, ax, ay, aw, ah)
    integer, intent(in) :: m, x, y, ax, ay, aw, ah
    menu_open = m
    pop_x = x
    pop_y = y
    anc_x = ax
    anc_y = ay
    anc_w = aw
    anc_h = ah
  end subroutine

  ! Draw the open drop-down menu from the item list and return the chosen action (0 if none).
  integer function menu_run()
    integer :: i, y, w, kw, h, iy
    logical :: over
    menu_run = 0
    w = 60
    kw = 0
    h = 4
    do i = 1, mi_n
      w = max(w, text_width(trim(mi_lab(i))) + 40)
      kw = max(kw, text_width(trim(mi_key(i))))
      if (mi_act(i) == 0) then
        h = h + 8
      else
        h = h + 18
      end if
    end do
    if (kw > 0) w = w + kw + 20
    pop_w = w
    pop_h = h
    if (pop_x + w > SW) pop_x = SW - w
    if (pop_y + h > SH - 28) pop_y = max(0, SH - 28 - h)
    call clip_reset()
    call fill(pop_x, pop_y, w, h, C_FACE)
    call bevel(pop_x, pop_y, w, h, BV_WINDOW)
    y = pop_y + 2
    do i = 1, mi_n
      if (mi_act(i) == 0) then
        call etched_h(pop_x + 2, y + 3, w - 4)
        y = y + 8
        cycle
      end if
      iy = y
      over = in_rect(pop_x + 3, iy, w - 6, 18)
      if (over .and. .not. mi_dis(i)) then
        call fill(pop_x + 3, iy, w - 6, 18, C_NAVY)
        call menu_item_text(i, pop_x, iy, w, C_WHITE)
        if (mi_chk(i)) call art_mono(pop_x + 8, iy + 6, 7, 7, GL_CHECK, C_WHITE)
        if (lrelease) then
          menu_run = mi_act(i)
          menu_open = 0
          mouse_taken = .true.
        end if
      else if (mi_dis(i)) then
        call text_disabled(pop_x + 20, iy + 5, trim(mi_lab(i)))
        if (len_trim(mi_key(i)) > 0) call text_disabled(pop_x + w - 10 - text_width(trim(mi_key(i))), &
             iy + 5, trim(mi_key(i)))
      else
        call menu_item_text(i, pop_x, iy, w, C_BLACK)
        if (mi_chk(i)) call art(pop_x + 8, iy + 6, 7, 7, GL_CHECK, 1)
      end if
      y = y + 18
    end do
  end function

  subroutine menu_item_text(i, x, y, w, c)
    integer, intent(in) :: i, x, y, w, c
    call text(x + 20, y + 5, trim(mi_lab(i)), c)
    if (len_trim(mi_key(i)) > 0) call text(x + w - 10 - text_width(trim(mi_key(i))), y + 5, trim(mi_key(i)), c)
  end subroutine

  ! ============================================================== mouse pointer
  subroutine draw_pointer(kind)
    integer, intent(in) :: kind
    call clip_reset()
    select case (kind)
    case (1)
      call art(mx - 5, my - 5, 12, 12, GL_MOVE, 1)
    case default
      call art(mx, my, 11, 19, GL_ARROW, 1)
    end select
  end subroutine

end module ui
