! app.f90 - Particle Lab 95: the desktop, the windows and the glue between the UI and the simulation.
! The browser calls the bind(c) procedures at the bottom; nothing else crosses the Fortran boundary.
module app
  use iso_c_binding
  use gfx
  use font
  use icons
  use ui
  use elements
  use sim
  implicit none

  ! ---- windows --------------------------------------------------------------
  integer, parameter :: W_MAIN = 1, W_ELEM = 2, W_CTRL = 3, W_MON = 4, W_PROPS = 5, &
       W_HELP = 6, W_ABOUT = 7, W_CONFIRM = 8, W_WELCOME = 9

  ! ---- menu actions -------------------------------------------------------
  integer, parameter :: A_NEW = 1, A_EXIT = 2, A_CLEAR = 3, A_RESET_T = 4, A_DEL_SEL = 5, &
       A_BORDER = 6, A_SAVE = 10, A_LOAD = 20, A_VIEW_NORMAL = 30, A_VIEW_HEAT = 31, &
       A_WIN = 80, A_PAUSE = 40, A_STEP = 41, A_SPEED = 90, A_HEAT = 48, A_GRAV = 49, &
       A_SCENE = 50, A_HELP = 60, A_ABOUT = 61, A_SHUTDOWN = 70, A_WELCOME = 71
  ! A_WIN + w opens window w; A_SPEED + k sets speed k; A_SAVE/A_LOAD + slot; A_SCENE + n

  integer, parameter :: M_FILE = 1, M_EDIT = 2, M_VIEW = 3, M_SIM = 4, M_SCENES = 5, M_HELP = 6, &
       NMENU = 6, M_START = 100

  character(len=12), parameter :: MENU_TITLES(NMENU) = [ character(len=12) :: &
       "File", "Edit", "View", "Simulation", "Scenes", "Help" ]
  character(len=20), parameter :: SCENE_NAMES(6) = [ character(len=20) :: &
       "Volcano", "Garden", "Demolition", "Circuit", "Fire and Ice", "Fireworks Night" ]

  ! ---- application state -------------------------------------------------------
  integer :: sel = SAND
  integer :: brush_r = 4, brush_shape = 1
  logical :: replace_mode = .false.
  logical :: paused = .false.
  integer :: speed = 2                 ! 1 = half speed, 2 = normal, 3..5 = 2x..4x
  integer :: view_mode = 1             ! 1 = normal, 2 = heat map
  logical :: step_once = .false.
  integer :: frame_no = 0
  integer :: boot_frames = 0
  integer :: shut_state = 0            ! 0 running, 1 shutting down, 2 safe to turn off
  integer :: shut_timer = 0
  integer :: clock_min = 0
  character(len=40) :: doc_name = "Untitled"

  ! canvas placement this frame and the mouse capture state
  integer :: cvx = 0, cvy = 0
  integer :: cap = 0                   ! 1 = left button painting, 2 = right button erasing
  integer :: last_cx = 0, last_cy = 0
  logical :: over_canvas = .false.
  integer :: hover_cx = 0, hover_cy = 0

  ! frame-rate and monitor history
  integer :: fps = 0, fps_frames = 0, fps_t0 = 0, steps_sec = 0, steps_count = 0
  integer, parameter :: NHIST = 150
  integer :: hist_parts(NHIST) = 0, hist_fire(NHIST) = 0, hist_tmax(NHIST) = 0
  integer :: hist_n = 0

  ! dialogs
  integer :: confirm_act = 0
  character(len=64) :: confirm_l1 = ' ', confirm_l2 = ' '
  logical :: confirm_dim = .false.
  integer :: tip_no = 1
  integer :: desk_sel = 0
  integer :: io_pending = 0            ! slot just saved, for the page to persist
  integer :: msg_until = 0
  character(len=64) :: msg_text = ' '

  integer, parameter :: NTIPS = 8
  character(len=60), parameter :: TIPS(NTIPS*2) = [ character(len=60) :: &
    "Pour water onto lava and watch it turn to stone and steam.", "", &
    "Paint Spark onto metal. A Battery keeps the current flowing.", "Electricity sets off C-4 and heats wires.", &
    "Drop Seeds onto Dirt, then water them. They grow tall.", "Plants drink water and burn very well.", &
    "Gunpowder explodes in chains. Light one grain with Fire.", "Nitro and C-4 make much bigger blasts.", &
    "Press H for the heat view. Every particle has a", "temperature, and heat flows between them.", &
    "The Push tool shoves particles around. Drag it through", "sand or water.", &
    "Clone copies the first thing that touches it.", "Put water on it for an endless waterfall.", &
    "Every pixel, window and letter on this screen is drawn", "by Fortran code compiled to WebAssembly." ]

contains

  ! ============================================================== setup
  subroutine app_init(rseed)
    integer, intent(in) :: rseed
    call font_init()
    call sim_init(rseed)
    nz = 0
    call win_setup(W_MAIN, 4, 4, 652, 501, "Particle Lab 95", .true.)
    call win_setup(W_ELEM, 660, 4, 136, 357, "Elements", .true.)
    call win_setup(W_CTRL, 660, 370, 136, 200, "Brush", .true.)
    call win_setup(W_MON, 150, 120, 334, 262, "System Monitor", .false.)
    call win_setup(W_PROPS, 390, 110, 260, 300, "Properties", .false.)
    call win_setup(W_HELP, 120, 70, 400, 352, "Particle Lab Help", .false.)
    call win_setup(W_ABOUT, 240, 170, 320, 210, "About Particle Lab 95", .false.)
    call win_setup(W_CONFIRM, 250, 220, 300, 128, "Particle Lab 95", .false.)
    call win_setup(W_WELCOME, 150, 130, 420, 250, "Welcome", .true.)
    wcanmin(W_ABOUT) = .false.
    wcanmin(W_CONFIRM) = .false.
    wcanmin(W_WELCOME) = .false.
    call bring_front(W_WELCOME)
    call scene(2)
    doc_name = "Garden"
    call update_title()
    call sim_stats()
    boot_frames = 0
  end subroutine

  subroutine update_title()
    wtitle(W_MAIN) = "Particle Lab 95 - " // trim(doc_name)
  end subroutine

  subroutine flash(s)
    character(len=*), intent(in) :: s
    msg_text = s
    msg_until = now_ms + 2500
  end subroutine

  ! ============================================================== frame
  subroutine app_frame(x, y, buttons, wheel_delta, t, clockm)
    integer, intent(in) :: x, y, buttons, wheel_delta, t, clockm
    integer :: i, k, steps
    call ui_begin_frame(x, y, buttons, wheel_delta, t)
    clock_min = clockm
    frame_no = frame_no + 1

    fps_frames = fps_frames + 1
    if (t - fps_t0 >= 1000) then
      fps = fps_frames
      steps_sec = steps_count
      fps_frames = 0
      steps_count = 0
      fps_t0 = t
    end if

    ! Boot splash and shutdown screens take over the whole display.
    if (boot_frames < 75) then
      boot_frames = boot_frames + 1
      if (lpress .or. nkeys > 0) boot_frames = 75
      call draw_boot()
      call ui_end_frame()
      return
    end if
    if (shut_state == 2) then
      call draw_safe_off()
      if (lpress .or. nkeys > 0) then
        shut_state = 0
        boot_frames = 0
        call app_reboot()
      end if
      call ui_end_frame()
      return
    end if

    do i = 1, nkeys
      call handle_key(keyq(i))
    end do

    ! ---- simulate ----
    steps = 0
    if (shut_state == 0) then
      if (.not. paused) then
        select case (speed)
        case (1)
          if (mod(frame_no, 2) == 0) steps = 1
        case default
          steps = speed - 1
        end select
      else if (step_once) then
        steps = 1
      end if
    end if
    step_once = .false.
    do k = 1, steps
      call sim_step()
    end do
    steps_count = steps_count + steps
    if (mod(frame_no, 10) == 0) then
      call sim_stats()
      call push_history()
    end if

    ! ---- draw ----
    call clip_reset()
    call draw_desktop()
    do i = 1, nz
      k = zord(i)
      if (.not. wopen(k) .or. wmin(k)) cycle
      call draw_window(k)
    end do
    call clip_reset()
    call draw_taskbar()
    if (menu_open > 0 .and. menu_open /= M_START) then
      call build_menu(menu_open)
      k = menu_run()
      if (k /= 0) call do_action(k)
    else if (menu_open == M_START) then
      k = start_menu_run()
      if (k /= 0) call do_action(k)
    end if
    call draw_tooltip()

    if (shut_state == 1) then
      shut_timer = shut_timer + 1
      call checker_dim()
      call draw_shutting_down()
      if (shut_timer > 70) shut_state = 2
    end if

    if (over_canvas .and. drag_win == 0 .and. menu_open == 0) then
      call draw_brush_cursor()
    else if (drag_win > 0) then
      call draw_pointer(1)
    else
      call draw_pointer(0)
    end if
    call ui_end_frame()
  end subroutine

  subroutine app_reboot()
    call show_window(W_MAIN)
    call show_window(W_ELEM)
    call show_window(W_CTRL)
    modal_win = 0
    wopen(W_CONFIRM) = .false.
    menu_open = 0
  end subroutine

  subroutine push_history()
    integer :: i
    do i = 1, NHIST - 1
      hist_parts(i) = hist_parts(i + 1)
      hist_fire(i) = hist_fire(i + 1)
      hist_tmax(i) = hist_tmax(i + 1)
    end do
    hist_parts(NHIST) = n_parts
    hist_fire(NHIST) = n_burning
    hist_tmax(NHIST) = nint(max(0.0, min(3000.0, t_max)))
    hist_n = min(NHIST, hist_n + 1)
  end subroutine

  ! ============================================================== keyboard
  subroutine handle_key(k)
    integer, intent(in) :: k
    if (k == 27) then                                  ! Esc
      if (menu_open /= 0) then
        menu_open = 0
      else if (modal_win > 0) then
        wopen(modal_win) = .false.
        modal_win = 0
      else if (wopen(W_WELCOME)) then
        wopen(W_WELCOME) = .false.
      end if
      return
    end if
    if (modal_win == W_CONFIRM .and. k == 13) then     ! Enter = Yes
      wopen(W_CONFIRM) = .false.
      modal_win = 0
      call do_action(confirm_act)
      return
    end if
    if (modal_win == W_ABOUT .and. k == 13) then
      wopen(W_ABOUT) = .false.
      modal_win = 0
      return
    end if
    if (modal_win > 0) return
    select case (k)
    case (32); call do_action(A_PAUSE)                 ! Space
    case (190, 83); call do_action(A_STEP)             ! . or S
    case (72); view_mode = 3 - view_mode               ! H
    case (71); call do_action(A_GRAV)                  ! G
    case (219, 189, 109); brush_r = max(0, brush_r - 1) ! [ -
    case (221, 187, 107); brush_r = min(25, brush_r + 1) ! ] +
    case (112); call do_action(A_HELP)                 ! F1
    case (46); call do_action(A_NEW)                   ! Delete
    case (77); call do_action(A_WIN + W_MON)           ! M
    case (80); call do_action(A_WIN + W_PROPS)         ! P
    case (48); sel = T_ERASE                           ! 0
    case (49); sel = SAND
    case (50); sel = WATER
    case (51); sel = WALL
    case (52); sel = FIRE
    case (53); sel = WOOD
    case (54); sel = OIL
    case (55); sel = LAVA
    case (56); sel = GUNPOWDER
    case (57); sel = PLANT
    end select
  end subroutine

  ! ============================================================== actions
  subroutine do_action(a)
    integer, intent(in) :: a
    integer :: s
    select case (a)
    case (A_NEW)
      call ask(A_CLEAR, "Clear the whole simulation?", "Everything that is not saved will be lost.", .false.)
    case (A_CLEAR)
      call sim_clear()
      doc_name = "Untitled"
      call update_title()
      call flash("Simulation cleared")
    case (A_EXIT)
      call ask(A_SHUTDOWN, "Are you sure you want to shut down", "Particle Lab 95?", .true.)
    case (A_SHUTDOWN)
      shut_state = 1
      shut_timer = 0
      menu_open = 0
    case (A_RESET_T)
      call reset_temps()
      call flash("Temperatures reset")
    case (A_DEL_SEL)
      if (sel > 0) call remove_element(sel)
    case (A_BORDER)
      call fill_box(1, 1, GW, 2, WALL)
      call fill_box(1, GH - 1, GW, GH, WALL)
      call fill_box(1, 1, 2, GH, WALL)
      call fill_box(GW - 1, 1, GW, GH, WALL)
    case (A_SAVE + 1:A_SAVE + NSLOT)
      s = a - A_SAVE
      call save_slot(s)
      io_pending = s
      call flash("Saved to slot " // achar(48 + s))
    case (A_LOAD + 1:A_LOAD + NSLOT)
      s = a - A_LOAD
      call load_slot(s)
      doc_name = "Slot " // achar(48 + s)
      call update_title()
      call flash("Loaded slot " // achar(48 + s))
    case (A_VIEW_NORMAL)
      view_mode = 1
    case (A_VIEW_HEAT)
      view_mode = 2
    case (A_WIN + 1:A_WIN + 9)
      s = a - A_WIN
      if (s == W_ABOUT) then
        call open_modal(W_ABOUT)
      else if (wopen(s) .and. .not. wmin(s) .and. focus_win == s .and. s /= W_MAIN) then
        wopen(s) = .false.
      else
        call show_window(s)
      end if
    case (A_PAUSE)
      paused = .not. paused
    case (A_STEP)
      paused = .true.
      step_once = .true.
    case (A_SPEED + 1:A_SPEED + 5)
      speed = a - A_SPEED
    case (A_HEAT)
      heat_on = .not. heat_on
    case (A_GRAV)
      gdir = -gdir
      if (gdir < 0) then
        call flash("Gravity reversed")
      else
        call flash("Gravity normal")
      end if
    case (A_SCENE + 1:A_SCENE + 6)
      s = a - A_SCENE
      call scene(s)
      doc_name = SCENE_NAMES(s)
      call update_title()
      call sim_stats()
      if (s == 3) call flash("Tip: light the fuse on the left with Fire")
    case (A_HELP)
      call show_window(W_HELP)
    case (A_ABOUT)
      call open_modal(W_ABOUT)
    case (A_WELCOME)
      call show_window(W_WELCOME)
    end select
  end subroutine

  subroutine ask(act, l1, l2, dim)
    integer, intent(in) :: act
    character(len=*), intent(in) :: l1, l2
    logical, intent(in) :: dim
    confirm_act = act
    confirm_l1 = l1
    confirm_l2 = l2
    confirm_dim = dim
    if (dim) then
      wtitle(W_CONFIRM) = "Shut Down Particle95"
    else
      wtitle(W_CONFIRM) = "Particle Lab 95"
    end if
    call open_modal(W_CONFIRM)
  end subroutine

  subroutine open_modal(w)
    integer, intent(in) :: w
    call show_window(w)
    wx(w) = (SW - ww(w))/2
    wy(w) = (SH - 28 - wh(w))/2
    modal_win = w
    menu_open = 0
  end subroutine

  ! ============================================================== menus
  subroutine build_menu(m)
    integer, intent(in) :: m
    integer :: i
    call menu_clear()
    select case (m)
    case (M_FILE)
      call menu_add("New", "Del", A_NEW, .false., .false.)
      call menu_sep()
      do i = 1, NSLOT
        call menu_add("Save to Slot " // achar(48 + i), "", A_SAVE + i, .false., .false.)
      end do
      call menu_sep()
      do i = 1, NSLOT
        call menu_add("Load Slot " // achar(48 + i), "", A_LOAD + i, .false., .not. slot_used(i))
      end do
      call menu_sep()
      call menu_add("Exit", "", A_EXIT, .false., .false.)
    case (M_EDIT)
      call menu_add("Clear All", "", A_NEW, .false., .false.)
      call menu_add("Delete All " // trim(sel_name()), "", A_DEL_SEL, .false., sel <= 0)
      call menu_add("Reset Temperatures", "", A_RESET_T, .false., .false.)
      call menu_sep()
      call menu_add("Draw Border Walls", "", A_BORDER, .false., .false.)
    case (M_VIEW)
      call menu_add("Normal", "", A_VIEW_NORMAL, view_mode == 1, .false.)
      call menu_add("Heat Map", "H", A_VIEW_HEAT, view_mode == 2, .false.)
      call menu_sep()
      call menu_add("Elements", "", A_WIN + W_ELEM, wopen(W_ELEM), .false.)
      call menu_add("Brush", "", A_WIN + W_CTRL, wopen(W_CTRL), .false.)
      call menu_add("System Monitor", "M", A_WIN + W_MON, wopen(W_MON), .false.)
      call menu_add("Properties", "P", A_WIN + W_PROPS, wopen(W_PROPS), .false.)
    case (M_SIM)
      call menu_add("Pause", "Space", A_PAUSE, paused, .false.)
      call menu_add("Step One Frame", ".", A_STEP, .false., .false.)
      call menu_sep()
      call menu_add("Half Speed", "", A_SPEED + 1, speed == 1, .false.)
      call menu_add("Normal Speed", "", A_SPEED + 2, speed == 2, .false.)
      call menu_add("Double Speed", "", A_SPEED + 3, speed == 3, .false.)
      call menu_add("Triple Speed", "", A_SPEED + 4, speed == 4, .false.)
      call menu_add("Ludicrous Speed", "", A_SPEED + 5, speed == 5, .false.)
      call menu_sep()
      call menu_add("Heat Simulation", "", A_HEAT, heat_on, .false.)
      call menu_add("Reverse Gravity", "G", A_GRAV, gdir < 0, .false.)
    case (M_SCENES)
      do i = 1, 6
        call menu_add(trim(SCENE_NAMES(i)), "", A_SCENE + i, .false., .false.)
      end do
    case (M_HELP)
      call menu_add("Help Topics", "F1", A_HELP, .false., .false.)
      call menu_add("Tip of the Day", "", A_WELCOME, .false., .false.)
      call menu_sep()
      call menu_add("About Particle Lab 95", "", A_ABOUT, .false., .false.)
    end select
  end subroutine

  character(len=12) function sel_name()
    integer :: c
    call pal_info(sel, sel_name, c)
  end function

  ! The Start menu: a navy banner on the left and big items with icons.
  integer function start_menu_run()
    integer :: i, y, w, h, iy, n
    integer :: acts(12)
    character(len=24) :: labs(12)
    start_menu_run = 0
    n = 0
    call sm_item(n, acts, labs, A_WIN + W_MAIN, "Particle Lab")
    call sm_item(n, acts, labs, A_WIN + W_ELEM, "Elements")
    call sm_item(n, acts, labs, A_WIN + W_CTRL, "Brush")
    call sm_item(n, acts, labs, A_WIN + W_MON, "System Monitor")
    call sm_item(n, acts, labs, A_WIN + W_PROPS, "Properties")
    call sm_item(n, acts, labs, A_SCENE + 1, "Load a Scene...")
    call sm_item(n, acts, labs, 0, "-")
    call sm_item(n, acts, labs, A_HELP, "Help")
    call sm_item(n, acts, labs, A_ABOUT, "About")
    call sm_item(n, acts, labs, 0, "-")
    call sm_item(n, acts, labs, A_EXIT, "Shut Down...")
    w = 170
    h = 6
    do i = 1, n
      if (acts(i) == 0) then
        h = h + 8
      else
        h = h + 26
      end if
    end do
    pop_x = 2
    pop_y = SH - 28 - h + 2
    pop_w = w
    pop_h = h
    call fill(pop_x, pop_y, w, h, C_FACE)
    call bevel(pop_x, pop_y, w, h, BV_WINDOW)
    call vgradient(pop_x + 3, pop_y + 3, 22, h - 6, C_BLACK, C_SHADOW)
    call text_vertical(pop_x + 8, pop_y + h - 8, "Particle", C_FACE, 1, .true.)
    call text_vertical(pop_x + 8, pop_y + h - 8 - text_width_bold("Particle") - 4, "95", C_WHITE, 1, .true.)
    y = pop_y + 3
    do i = 1, n
      if (acts(i) == 0) then
        call etched_h(pop_x + 27, y + 3, w - 30)
        y = y + 8
        cycle
      end if
      iy = y
      if (in_rect(pop_x + 26, iy, w - 29, 26)) then
        call fill(pop_x + 26, iy, w - 29, 26, C_NAVY)
        call text(pop_x + 56, iy + 9, trim(labs(i)), C_WHITE)
        if (lrelease) then
          start_menu_run = acts(i)
          menu_open = 0
          mouse_taken = .true.
        end if
      else
        call text(pop_x + 56, iy + 9, trim(labs(i)), C_BLACK)
      end if
      call draw_action_icon(acts(i), pop_x + 32, iy + 5)
      y = y + 26
    end do
  end function

  subroutine sm_item(n, acts, labs, act, label)
    integer, intent(inout) :: n
    integer, intent(inout) :: acts(12)
    character(len=24), intent(inout) :: labs(12)
    integer, intent(in) :: act
    character(len=*), intent(in) :: label
    n = n + 1
    acts(n) = act
    labs(n) = label
  end subroutine

  subroutine draw_action_icon(a, x, y)
    integer, intent(in) :: a, x, y
    select case (a)
    case (A_WIN + W_MAIN); call art(x, y, 16, 16, IC_APP, 1)
    case (A_WIN + W_ELEM); call art(x, y, 16, 16, IC_PALETTE, 1)
    case (A_WIN + W_CTRL); call art(x, y, 16, 16, IC_BRUSH, 1)
    case (A_WIN + W_MON); call art(x, y, 16, 16, IC_MONITOR, 1)
    case (A_WIN + W_PROPS); call art(x, y, 16, 16, IC_PROPS, 1)
    case (A_SCENE + 1); call art(x, y, 16, 16, IC_SCENE, 1)
    case (A_HELP); call art(x, y, 16, 16, IC_HELP, 1)
    case (A_ABOUT); call art(x, y, 16, 16, IC_INFO, 1)
    case (A_EXIT); call art(x, y, 16, 16, IC_SHUTDOWN, 1)
    end select
  end subroutine

  ! ============================================================== desktop & taskbar
  subroutine draw_desktop()
    integer :: i, x, y, act
    character(len=16) :: lab
    call fill(0, 0, SW, SH - 28, C_TEAL)
    cur_win = 0
    do i = 1, 5
      x = 14 + (i - 1)*76
      y = 516
      select case (i)
      case (1); lab = "Particle Lab"; act = A_WIN + W_MAIN
      case (2); lab = "Monitor"; act = A_WIN + W_MON
      case (3); lab = "Properties"; act = A_WIN + W_PROPS
      case (4); lab = "Help"; act = A_HELP
      case default; lab = "Scenes"; act = 0
      end select
      if (hit(x, y, 64, 50)) then
        if (lpress) then
          desk_sel = i
          mouse_taken = .true.
          if (dblclick) then
            if (act /= 0) then
              call do_action(act)
            else
              call menu_open_at(M_SCENES, mx, my - 120, 0, 0, 0, 0)
            end if
          end if
        end if
      end if
      select case (i)
      case (1); call art(x + 16, y, 16, 16, IC_APP, 2)
      case (2); call art(x + 16, y, 16, 16, IC_MONITOR, 2)
      case (3); call art(x + 16, y, 16, 16, IC_PROPS, 2)
      case (4); call art(x + 16, y, 16, 16, IC_HELP, 2)
      case default; call art(x + 16, y, 16, 16, IC_SCENE, 2)
      end select
      call desktop_label(x + 32, y + 36, trim(lab), desk_sel == i)
    end do
    if (lpress .and. hot_win == 0 .and. .not. mouse_taken) desk_sel = 0
  end subroutine

  subroutine desktop_label(cx, y, s, selected)
    integer, intent(in) :: cx, y
    character(len=*), intent(in) :: s
    logical, intent(in) :: selected
    integer :: w
    w = text_width(s)
    if (selected) then
      call fill(cx - w/2 - 2, y - 1, w + 4, 12, C_NAVY)
      call dotrect(cx - w/2 - 2, y - 1, w + 4, 12, C_YELLOW)
    end if
    call text(cx - w/2, y + 1, s, C_WHITE)
  end subroutine

  subroutine draw_taskbar()
    integer :: y, x, i, w, bw, n, hh, mm
    character(len=16) :: clk
    logical :: down
    character(len=8) :: ampm
    y = SH - 28
    cur_win = TASKBAR
    call fill(0, y, SW, 28, C_FACE)
    call hline(0, y, SW, C_LIGHT)
    call hline(0, y + 1, SW, C_WHITE)

    ! Start button
    down = menu_open == M_START
    if (hit(2, y + 4, 54, 22) .and. lpress) then
      if (menu_open == M_START) then
        menu_open = 0
      else
        call menu_open_at(M_START, 2, 0, 2, y + 4, 54, 22)
      end if
      mouse_taken = .true.
      down = menu_open == M_START
    end if
    call fill(2, y + 4, 54, 22, C_FACE)
    if (down) then
      call bevel(2, y + 4, 54, 22, BV_PRESSED)
      call art(6, y + 7, 16, 16, IC_LOGO, 1)
      call text_bold(24, y + 11, "Start", C_BLACK)
      call dotrect(5, y + 7, 48, 16, C_BLACK)
    else
      call bevel(2, y + 4, 54, 22, BV_BUTTON)
      call art(5, y + 6, 16, 16, IC_LOGO, 1)
      call text_bold(23, y + 10, "Start", C_BLACK)
    end if

    ! One button per open window
    n = 0
    do i = 1, MAXW
      if (wopen(i) .and. i /= W_CONFIRM) n = n + 1
    end do
    bw = 140
    if (n > 0) bw = min(140, (SW - 64 - 80)/n - 3)
    x = 62
    do i = 1, MAXW
      if (.not. wopen(i) .or. i == W_CONFIRM) cycle
      down = focus_win == i .and. .not. wmin(i)
      if (hit(x, y + 4, bw, 22) .and. lpress) then
        if (wmin(i)) then
          wmin(i) = .false.
          call bring_front(i)
        else if (focus_win == i) then
          wmin(i) = .true.
          focus_win = 0
        else
          call bring_front(i)
        end if
        mouse_taken = .true.
        down = focus_win == i .and. .not. wmin(i)
      end if
      call fill(x, y + 4, bw, 22, C_FACE)
      if (down) then
        call checker(x + 2, y + 6, bw - 4, 18, C_WHITE, C_FACE)
        call bevel(x, y + 4, bw, 22, BV_PRESSED)
      else
        call bevel(x, y + 4, bw, 22, BV_BUTTON)
      end if
      call draw_window_icon(i, x + 4, y + 7)
      call clip_set(x + 22, y + 5, bw - 26, 20)
      if (down) then
        call text_bold(x + 23, y + 11, trim(wtitle(i)), C_BLACK)
      else
        call text_bold(x + 22, y + 10, trim(wtitle(i)), C_BLACK)
      end if
      call clip_reset()
      x = x + bw + 3
    end do

    ! Tray with the clock
    w = 72
    call bevel(SW - w - 3, y + 4, w, 22, BV_THIN_IN)
    hh = mod(clock_min/60, 24)
    mm = mod(clock_min, 60)
    ampm = " AM"
    if (hh >= 12) ampm = " PM"
    hh = mod(hh, 12)
    if (hh == 0) hh = 12
    clk = ' '
    call format_clock(hh, mm, clk)
    call text(SW - w + 6, y + 11, trim(clk) // trim(ampm), C_BLACK)
    if (hit(SW - w - 3, y + 4, w, 22)) then
      call note_hover(5000)
      call tooltip(5000, "Particle95 - powered by Fortran")
    end if
  end subroutine

  subroutine format_clock(hh, mm, s)
    integer, intent(in) :: hh, mm
    character(len=16), intent(inout) :: s
    character(len=16) :: b
    integer :: n
    call itoa(hh, b, n)
    s = b(1:n) // ":"
    s(n + 2:n + 2) = achar(48 + mm/10)
    s(n + 3:n + 3) = achar(48 + mod(mm, 10))
  end subroutine

  subroutine draw_window_icon(w, x, y)
    integer, intent(in) :: w, x, y
    select case (w)
    case (W_MAIN); call art(x, y, 16, 16, IC_APP, 1)
    case (W_ELEM); call art(x, y, 16, 16, IC_PALETTE, 1)
    case (W_CTRL); call art(x, y, 16, 16, IC_BRUSH, 1)
    case (W_MON); call art(x, y, 16, 16, IC_MONITOR, 1)
    case (W_PROPS); call art(x, y, 16, 16, IC_PROPS, 1)
    case (W_HELP); call art(x, y, 16, 16, IC_HELP, 1)
    case (W_WELCOME); call art(x, y, 16, 16, IC_INFO, 1)
    case default; call art(x, y, 16, 16, IC_INFO, 1)
    end select
  end subroutine

  ! ============================================================== windows
  subroutine draw_window(w)
    integer, intent(in) :: w
    integer :: ox, oy
    select case (w)
    case (W_MAIN)
      call window_frame(w, IC_APP, ox, oy)
      call draw_main(ox, oy)
    case (W_ELEM)
      call window_frame(w, IC_PALETTE, ox, oy)
      call draw_elements(ox, oy)
    case (W_CTRL)
      call window_frame(w, IC_BRUSH, ox, oy)
      call draw_controls(ox, oy)
    case (W_MON)
      call window_frame(w, IC_MONITOR, ox, oy)
      call draw_monitor(ox, oy)
    case (W_PROPS)
      call window_frame(w, IC_PROPS, ox, oy)
      call draw_props(ox, oy)
    case (W_HELP)
      call window_frame(w, IC_HELP, ox, oy)
      call draw_help(ox, oy)
    case (W_ABOUT)
      call window_frame(w, IC_INFO, ox, oy)
      call draw_about(ox, oy)
    case (W_CONFIRM)
      if (confirm_dim) call checker_dim()
      call window_frame(w, IC_SHUTDOWN, ox, oy)
      call draw_confirm(ox, oy)
    case (W_WELCOME)
      call window_frame(w, IC_INFO, ox, oy)
      call draw_welcome(ox, oy)
    end select
    call clip_reset()
  end subroutine

  ! ---------------------------------------------------------------- main window
  subroutine draw_main(ox, oy)
    integer, intent(in) :: ox, oy
    integer :: i, x, tw, y, n
    character(len=16) :: b
    character(len=40) :: s

    ! menu bar
    x = ox + 2
    do i = 1, NMENU
      tw = text_width(trim(MENU_TITLES(i))) + 14
      if (hit(x, oy, tw, 18)) then
        if (lpress) then
          if (menu_open == i) then
            menu_open = 0
          else
            call menu_open_at(i, x, oy + 18, x, oy, tw, 18)
          end if
          mouse_taken = .true.
        else if (menu_open > 0 .and. menu_open /= M_START .and. menu_open /= i) then
          call menu_open_at(i, x, oy + 18, x, oy, tw, 18)   ! slide across the menu bar
        end if
      end if
      if (menu_open == i) then
        call bevel(x, oy, tw, 18, BV_THIN_IN)
        call text(x + 8, oy + 6, trim(MENU_TITLES(i)), C_BLACK)
        call hline(x + 8, oy + 15, gwid(ichar(MENU_TITLES(i)(1:1))), C_BLACK)
      else
        call text(x + 7, oy + 5, trim(MENU_TITLES(i)), C_BLACK)
        call hline(x + 7, oy + 14, gwid(ichar(MENU_TITLES(i)(1:1))), C_BLACK)
      end if
      x = x + tw
    end do
    call etched_h(ox - 1, oy + 19, ww(W_MAIN) - 6)

    ! toolbar
    y = oy + 22
    x = ox + 2
    if (icon_button(101, x, y, IC_NEW, .false.)) call do_action(A_NEW)
    call tooltip(101, "New")
    x = x + 24
    if (icon_button(102, x, y, IC_OPEN, .false.)) call do_action(A_LOAD + 1)
    call tooltip(102, "Load slot 1")
    x = x + 24
    if (icon_button(103, x, y, IC_SAVE, .false.)) call do_action(A_SAVE + 1)
    call tooltip(103, "Save to slot 1")
    x = x + 28
    call etched_v(x - 3, y + 1, 20)
    if (paused) then
      if (icon_button(104, x, y, IC_PLAY, .false.)) call do_action(A_PAUSE)
      call tooltip(104, "Resume (Space)")
    else
      if (icon_button(104, x, y, IC_PAUSE, .false.)) call do_action(A_PAUSE)
      call tooltip(104, "Pause (Space)")
    end if
    x = x + 24
    if (icon_button(105, x, y, IC_STEP, .false.)) call do_action(A_STEP)
    call tooltip(105, "Step one frame (.)")
    x = x + 28
    call etched_v(x - 3, y + 1, 20)
    if (icon_button(106, x, y, IC_HEAT, view_mode == 2)) view_mode = 3 - view_mode
    call tooltip(106, "Heat map view (H)")
    x = x + 24
    if (icon_button(107, x, y, IC_GRAVITY, gdir < 0)) call do_action(A_GRAV)
    call tooltip(107, "Reverse gravity (G)")
    x = x + 28
    call etched_v(x - 3, y + 1, 20)
    if (icon_button(108, x, y, IC_MONITOR, wopen(W_MON))) call do_action(A_WIN + W_MON)
    call tooltip(108, "System Monitor (M)")
    x = x + 24
    if (icon_button(109, x, y, IC_PROPS, wopen(W_PROPS))) call do_action(A_WIN + W_PROPS)
    call tooltip(109, "Element properties (P)")
    x = x + 24
    if (icon_button(110, x, y, IC_HELP, .false.)) call do_action(A_HELP)
    call tooltip(110, "Help (F1)")
    x = x + 34
    ! current element indicator on the toolbar
    call bevel(x, y + 2, 150, 19, BV_THIN_IN)
    call draw_swatch(x + 4, y + 6, sel)
    call text(x + 18, y + 7, trim(sel_name()), C_BLACK)
    n = text_at(x + 80, y + 7, "Brush", C_SHADOW)
    n = text_int(n + 3, y + 7, brush_r, C_BLACK)

    ! simulation canvas
    call bevel(ox, oy + 48, 644, 404, BV_FIELD)
    cvx = ox + 2
    cvy = oy + 50
    call render_sim(cvx, cvy)
    call canvas_input()

    ! status bar
    y = oy + 456
    if (msg_until > now_ms) then
      call panel(ox, y, 140, 18, trim(msg_text))
    else if (paused) then
      call panel(ox, y, 140, 18, "Paused")
    else
      call panel(ox, y, 140, 18, "Running")
    end if
    if (over_canvas) then
      s = ' '
      call itoa(hover_cx - 1, b, n)
      s = "X " // b(1:n)
      call itoa(hover_cy - 1, b, n)
      s = trim(s) // "  Y " // b(1:n)
      call panel(ox + 142, y, 80, 18, trim(s))
      s = e_name(el(hover_cx, hover_cy))
      call itoa(nint(tmp(hover_cx, hover_cy)), b, n)
      s = trim(s) // ", " // b(1:n) // " C"
      if (burn(hover_cx, hover_cy) > 0) s = trim(s) // " (burning)"
      call panel(ox + 224, y, 200, 18, trim(s))
    else
      call panel(ox + 142, y, 80, 18, "")
      call panel(ox + 224, y, 200, 18, "")
    end if
    call itoa(n_parts, b, n)
    call panel(ox + 426, y, 130, 18, "Particles: " // b(1:n))
    call itoa(fps, b, n)
    call panel(ox + 558, y, 86, 18, b(1:n) // " fps")
  end subroutine

  subroutine draw_swatch(x, y, id)
    integer, intent(in) :: x, y, id
    character(len=12) :: nm
    integer :: c
    call pal_info(id, nm, c)
    call fill(x, y, 10, 10, c)
    call rect(x, y, 10, 10, C_BLACK)
    if (id == EMPTY .or. id == T_ERASE) call line(x, y + 9, x + 9, y, C_RED)
  end subroutine

  ! Painting, erasing and the other brush tools on the canvas.
  subroutine canvas_input()
    integer :: gx, gy, dx, dy, steps, i, n, sx, sy, cx, cy, tool
    over_canvas = hit(cvx, cvy, GW*2, GH*2) .and. modal_win == 0
    gx = (mx - cvx)/2 + 1
    gy = (my - cvy)/2 + 1
    gx = max(1, min(GW, gx))
    gy = max(1, min(GH, gy))
    if (over_canvas) then
      hover_cx = gx
      hover_cy = gy
      if (wheel /= 0) brush_r = max(0, min(25, brush_r - sign(1, wheel)))
    end if
    if (over_canvas .and. (lpress .or. rpress) .and. cap == 0) then
      if (lpress) then
        cap = 1
      else
        cap = 2
      end if
      last_cx = gx
      last_cy = gy
      if (cap == 1 .and. sel == T_PICK) then
        if (el(gx, gy) /= EMPTY .and. el(gx, gy) /= SPARK) sel = el(gx, gy)
        cap = 0
        return
      end if
    end if
    if (cap == 1 .and. .not. ldown) cap = 0
    if (cap == 2 .and. .not. rdown) cap = 0
    if (cap == 0) return
    if (cap == 1) then
      tool = sel
    else
      tool = T_ERASE
    end if

    dx = gx - last_cx
    dy = gy - last_cy
    if (tool == T_PUSH) then
      steps = min(6, max(abs(dx), abs(dy)))
      sx = 0
      sy = 0
      if (dx /= 0) sx = sign(1, dx)
      if (dy /= 0) sy = sign(1, dy)
      do i = 1, steps
        call push(last_cx + (dx*i)/max(1, steps), last_cy + (dy*i)/max(1, steps), max(2, brush_r), sx, sy)
      end do
    else
      ! interpolate along the drag so fast strokes leave no gaps
      n = max(abs(dx), abs(dy))/max(1, brush_r/2 + 1)
      do i = 0, n
        if (n == 0) then
          cx = gx
          cy = gy
        else
          cx = last_cx + (dx*i)/n
          cy = last_cy + (dy*i)/n
        end if
        call paint(cx, cy, brush_r, brush_shape, tool, replace_mode)
      end do
    end if
    last_cx = gx
    last_cy = gy
  end subroutine

  subroutine draw_brush_cursor()
    integer :: px, py, r, c
    call clip_set(cvx, cvy, GW*2, GH*2)
    px = cvx + (hover_cx - 1)*2 + 1
    py = cvy + (hover_cy - 1)*2 + 1
    r = brush_r*2 + 1
    c = C_WHITE
    if (sel == T_ERASE) c = rgb(255, 120, 120)
    if (brush_shape == 2) then
      call rect(px - r, py - r, 2*r + 1, 2*r + 1, c)
    else
      call circle(px, py, r, c)
    end if
    call hline(px - 4, py, 3, c)
    call hline(px + 2, py, 3, c)
    call vline(px, py - 4, 3, c)
    call vline(px, py + 2, 3, c)
    call clip_reset()
  end subroutine

  ! ---------------------------------------------------------------- rendering the world
  subroutine render_sim(ox, oy)
    integer, intent(in) :: ox, oy
    integer :: x, y, c, p, px, py
    logical :: fast
    fast = ox >= clx0 .and. oy >= cly0 .and. ox + GW*2 - 1 <= clx1 .and. oy + GH*2 - 1 <= cly1
    do y = 1, GH
      py = oy + (y - 1)*2
      do x = 1, GW
        if (view_mode == 2) then
          c = heat_color(x, y)
        else
          c = cell_color(x, y)
        end if
        px = ox + (x - 1)*2
        if (fast) then
          p = py*SW + px
          fb(p) = c
          fb(p + 1) = c
          fb(p + SW) = c
          fb(p + SW + 1) = c
        else
          call fill(px, py, 2, 2, c)
        end if
      end do
    end do
  end subroutine

  integer function ember_color(k)
    integer, intent(in) :: k
    select case (mod(k, 6))
    case (0); ember_color = rgb(255, 80, 80)
    case (1); ember_color = rgb(80, 255, 120)
    case (2); ember_color = rgb(90, 160, 255)
    case (3); ember_color = rgb(255, 230, 80)
    case (4); ember_color = rgb(255, 110, 255)
    case default; ember_color = rgb(255, 255, 255)
    end select
  end function

  integer function cell_color(x, y)
    integer, intent(in) :: x, y
    integer :: e, c, k, f
    real :: t
    e = el(x, y)
    t = tmp(x, y)
    select case (e)
    case (EMPTY)
      if (t > 150.0) then
        cell_color = blend(C_BLACK, rgb(110, 30, 0), min(150, int((t - 150.0)*0.12)))
      else if (t < -40.0) then
        cell_color = blend(C_BLACK, rgb(0, 40, 90), min(150, int((-40.0 - t)*0.6)))
      else
        cell_color = C_BLACK
      end if
      return
    case (FIRE)
      k = min(256, life(x, y)*9 + shade(x, y)*4)
      cell_color = blend(rgb(170, 20, 0), rgb(255, 230, 110), k)
      return
    case (EMBER)
      cell_color = blend(C_BLACK, ember_color(ctype(x, y)), min(256, 60 + life(x, y)*5))
      return
    case (SPARK)
      if (mod(shade(x, y) + tick, 2) == 0) then
        cell_color = rgb(255, 255, 200)
      else
        cell_color = rgb(255, 240, 60)
      end if
      return
    case (SMOKE)
      cell_color = blend(C_BLACK, e_color(SMOKE), min(256, life(x, y)*2))
      return
    case (STEAM)
      cell_color = blend(C_BLACK, shade_col(e_color(STEAM), shade(x, y) - 8), 170)
      return
    case (METHANE)
      cell_color = blend(C_BLACK, e_color(METHANE), 70)
      return
    case (LAVA)
      k = mod(shade(x, y)*16 + tick*3 + x*5, 512)
      if (k > 256) k = 512 - k
      cell_color = blend(rgb(220, 50, 0), rgb(255, 190, 40), k)
      return
    case (CLONE)
      if (ctype(x, y) /= 0) then
        cell_color = blend(e_color(CLONE), e_color(ctype(x, y)), 90)
      else
        cell_color = e_color(CLONE)
      end if
      return
    end select
    c = shade_col(e_color(e), ((shade(x, y) - 8)*e_vary(e))/8)
    if (burn(x, y) > 0) then
      f = mod(shade(x, y)*7 + tick*5, 200)
      c = blend(c, rgb(255, 150 + f/4, 20), 110 + f/3)
    end if
    if (t > 480.0 .and. e /= HEATER .and. e /= TORCH) then
      k = min(230, int((t - 480.0)*0.22))
      c = blend(c, rgb(255, min(255, 80 + k), 30), k)
    else if (t < -60.0 .and. e /= COOLER .and. e /= LN2) then
      c = blend(c, rgb(200, 230, 255), min(120, int((-60.0 - t)*0.6)))
    end if
    cell_color = c
  end function

  ! Heat map: deep blue (cold) through black (room temperature) to red, yellow and white.
  integer function heat_color(x, y)
    integer, intent(in) :: x, y
    real :: t
    integer :: c
    t = tmp(x, y)
    if (t < -100.0) then
      c = blend(rgb(200, 120, 255), rgb(0, 0, 255), int((t + 273.0)/173.0*256.0))
    else if (t < 0.0) then
      c = blend(rgb(0, 0, 255), rgb(0, 110, 160), int((t + 100.0)/100.0*256.0))
    else if (t < 20.0) then
      c = blend(rgb(0, 110, 160), rgb(48, 48, 52), int(t/20.0*256.0))
    else if (t < 100.0) then
      c = blend(rgb(48, 48, 52), rgb(40, 190, 0), int((t - 20.0)/80.0*256.0))
    else if (t < 600.0) then
      c = blend(rgb(40, 190, 0), rgb(255, 230, 0), int((t - 100.0)/500.0*256.0))
    else if (t < 1500.0) then
      c = blend(rgb(255, 230, 0), rgb(255, 30, 0), int((t - 600.0)/900.0*256.0))
    else
      c = blend(rgb(255, 30, 0), C_WHITE, min(256, int((t - 1500.0)/1500.0*256.0)))
    end if
    if (el(x, y) == EMPTY) c = blend(C_BLACK, c, 90)
    heat_color = c
  end function

  ! ---------------------------------------------------------------- elements window
  subroutine draw_elements(ox, oy)
    integer, intent(in) :: ox, oy
    integer :: i, x, y, id, c
    character(len=12) :: nm
    do i = 1, NPAL
      id = pal(i)
      x = ox + mod(i - 1, 2)*64
      y = oy + 2 + ((i - 1)/2)*13
      call pal_info(id, nm, c)
      if (pal_button(200 + i, x, y, 63, 13, nm, c, id == sel)) then
        sel = id
      end if
      if (id >= 0) then
        call tooltip(200 + i, trim(e_desc(id)))
        if (dblclick .and. hit(x, y, 63, 13)) call show_window(W_PROPS)
      else
        call tooltip(200 + i, trim(tool_desc(-id)))
      end if
    end do
    y = oy + 2 + ((NPAL + 1)/2)*13 + 4
    call bevel(ox, y, 128, 20, BV_THIN_IN)
    call draw_swatch(ox + 5, y + 5, sel)
    call text_bold(ox + 20, y + 6, trim(sel_name()), C_BLACK)
  end subroutine

  logical function pal_button(id, x, y, w, h, label, color, selected)
    integer, intent(in) :: id, x, y, w, h, color
    character(len=*), intent(in) :: label
    logical, intent(in) :: selected
    integer :: o
    pal_button = .false.
    if (hit(x, y, w, h)) then
      if (lpress) active_id = id
      call note_hover(id)
    end if
    o = 0
    if (selected .or. (active_id == id .and. in_rect(x, y, w, h))) then
      call fill(x, y, w, h, C_LIGHT)
      call bevel(x, y, w, h, BV_THIN_IN)
      o = 1
    else
      call fill(x, y, w, h, C_FACE)
      if (hit(x, y, w, h)) call bevel(x, y, w, h, BV_THIN_OUT)
    end if
    call fill(x + 3 + o, y + 2 + o, 8, 8, color)
    call rect(x + 3 + o, y + 2 + o, 8, 8, C_BLACK)
    call text(x + 14 + o, y + 2 + o, trim(label), C_BLACK)
    if (selected) call text(x + 15 + o, y + 2 + o, trim(label), C_BLACK)
    if (active_id == id .and. lpress .and. in_rect(x, y, w, h) .and. cur_win == hot_win) pal_button = .true.
  end function

  ! ---------------------------------------------------------------- brush window
  subroutine draw_controls(ox, oy)
    integer, intent(in) :: ox, oy
    integer :: n
    logical :: b
    character(len=16) :: s
    call groupbox(ox, oy, 128, 94, "Brush")
    n = text_at(ox + 8, oy + 14, "Size:", C_BLACK)
    n = text_int(n + 2, oy + 14, brush_r, C_BLACK)
    if (trackbar(301, ox + 6, oy + 26, 116, brush_r, 0, 25)) continue
    call tooltip(301, "Brush radius (mouse wheel or [ ])")
    if (radio(302, ox + 8, oy + 52, "Circle", brush_shape == 1)) brush_shape = 1
    if (radio(303, ox + 68, oy + 52, "Square", brush_shape == 2)) brush_shape = 2
    if (radio(304, ox + 8, oy + 70, "Spray", brush_shape == 3)) brush_shape = 3
    if (checkbox(305, ox + 64, oy + 70, "Replace", replace_mode)) continue
    call tooltip(305, "Paint over existing particles")

    call groupbox(ox, oy + 98, 128, 74, "Simulation")
    select case (speed)
    case (1); s = "1/2x"
    case (2); s = "1x"
    case (3); s = "2x"
    case (4); s = "3x"
    case default; s = "4x"
    end select
    n = text_at(ox + 8, oy + 112, "Speed:", C_BLACK)
    call text(n + 2, oy + 112, trim(s), C_BLACK)
    if (trackbar(306, ox + 6, oy + 124, 116, speed, 1, 5)) continue
    b = heat_on
    if (checkbox(307, ox + 8, oy + 152, "Heat", b)) heat_on = b
    call tooltip(307, "Simulate temperature and heat flow")
    b = paused
    if (checkbox(308, ox + 64, oy + 152, "Pause", b)) paused = b
  end subroutine

  ! ---------------------------------------------------------------- system monitor
  subroutine draw_monitor(ox, oy)
    integer, intent(in) :: ox, oy
    integer :: gx, gy, gw, gh, i, j, vmax, x0, y0, x1, y1, n, k, tot, off
    integer :: cpow, cliq, cgas, csol
    character(len=16) :: b

    call groupbox(ox + 2, oy + 2, 318, 134, "Activity")
    gx = ox + 12
    gy = oy + 18
    gw = 298
    gh = 96
    call fill(gx, gy, gw, gh, C_BLACK)
    call bevel(gx - 2, gy - 2, gw + 4, gh + 4, BV_FIELD)
    off = mod(frame_no/10, 12)
    do i = gx + 12 - off, gx + gw - 1, 12
      call vline(i, gy, gh, C_DKGREEN)
    end do
    do j = gy + 12, gy + gh - 1, 12
      call hline(gx, j, gw, C_DKGREEN)
    end do
    vmax = 1000
    do i = 1, NHIST
      vmax = max(vmax, hist_parts(i))
    end do
    call clip_set(gx, gy, gw, gh)
    do i = 2, NHIST
      x0 = gx + (i - 2)*2
      x1 = gx + (i - 1)*2
      y0 = gy + gh - 2 - (hist_parts(i - 1)*(gh - 4))/vmax
      y1 = gy + gh - 2 - (hist_parts(i)*(gh - 4))/vmax
      call line(x0, y0, x1, y1, C_GREEN)
      y0 = gy + gh - 2 - (hist_fire(i - 1)*(gh - 4))/vmax
      y1 = gy + gh - 2 - (hist_fire(i)*(gh - 4))/vmax
      call line(x0, y0, x1, y1, C_YELLOW)
      y0 = gy + gh - 2 - (hist_tmax(i - 1)*(gh - 4))/3000
      y1 = gy + gh - 2 - (hist_tmax(i)*(gh - 4))/3000
      call line(x0, y0, x1, y1, C_RED)
    end do
    call clip_reset()
    y0 = gy + gh + 6
    call fill(gx, y0 + 2, 8, 4, C_GREEN)
    n = text_at(gx + 12, y0, "Particles", C_BLACK)
    call fill(n + 6, y0 + 2, 8, 4, C_YELLOW)
    n = text_at(n + 18, y0, "Burning", C_BLACK)
    call fill(n + 6, y0 + 2, 8, 4, C_RED)
    n = text_at(n + 18, y0, "Hottest (0-3000 C)", C_BLACK)

    ! resource meter style bars, one per state of matter
    cpow = 0
    cliq = 0
    cgas = 0
    csol = 0
    do k = 1, NE - 1
      select case (e_kind(k))
      case (K_POWDER); cpow = cpow + cnt(k)
      case (K_LIQUID); cliq = cliq + cnt(k)
      case (K_GAS); cgas = cgas + cnt(k)
      case (K_SOLID); csol = csol + cnt(k)
      end select
    end do
    tot = GW*GH
    call groupbox(ox + 2, oy + 140, 318, 78, "Matter")
    call meter(ox + 12, oy + 154, "Powders", cpow, tot)
    call meter(ox + 12, oy + 169, "Liquids", cliq, tot)
    call meter(ox + 12, oy + 184, "Gases", cgas, tot)
    call meter(ox + 12, oy + 199, "Solids", csol, tot)

    y0 = oy + 224
    call itoa(fps, b, n)
    k = text_at(ox + 4, y0, "Frames/s:", C_BLACK)
    k = text_at(k + 2, y0, b(1:n), C_BLACK)
    call itoa(steps_sec, b, n)
    k = text_at(k + 10, y0, "Ticks/s:", C_BLACK)
    k = text_at(k + 2, y0, b(1:n), C_BLACK)
    call itoa(nint(t_min), b, n)
    k = text_at(k + 10, y0, "Temp:", C_BLACK)
    k = text_at(k + 2, y0, b(1:n), C_BLACK)
    call itoa(nint(t_max), b, n)
    k = text_at(k + 2, y0, "to " // b(1:n) // " C", C_BLACK)
  end subroutine

  subroutine meter(x, y, label, v, tot)
    integer, intent(in) :: x, y, v, tot
    character(len=*), intent(in) :: label
    integer :: w, nb, i, pct, n
    character(len=16) :: b
    call text(x, y + 2, label, C_BLACK)
    call bevel(x + 52, y, 200, 13, BV_THIN_IN)
    pct = (v*100)/max(1, tot)
    if (v > 0) pct = max(1, pct)
    w = (196*pct)/100
    nb = w/8
    do i = 0, nb - 1
      call fill(x + 54 + i*8, y + 2, 7, 9, C_NAVY)
    end do
    call itoa(v, b, n)
    call text(x + 258, y + 2, b(1:n), C_BLACK)
  end subroutine

  ! ---------------------------------------------------------------- properties window
  subroutine draw_props(ox, oy)
    integer, intent(in) :: ox, oy
    integer :: y, c, e, k
    character(len=12) :: nm
    call pal_info(sel, nm, c)
    call fill(ox + 6, oy + 6, 32, 32, c)
    call rect(ox + 5, oy + 5, 34, 34, C_BLACK)
    call text_big(ox + 48, oy + 8, trim(nm), C_BLACK, 2)
    call etched_h(ox + 2, oy + 44, 244)
    y = oy + 50
    if (sel < 0) then
      call text(ox + 6, y, "Tool", C_SHADOW)
      call wrap(ox + 6, y + 16, 236, trim(tool_desc(-sel)))
      return
    end if
    e = sel
    call prop_row(ox, y, "State", trim(kind_name(e_kind(e))))
    y = y + 14
    call prop_num(ox, y, "Density", e_dens(e), "")
    y = y + 14
    call prop_num(ox, y, "Heat conductivity", nint(e_cond(e)*100.0), "%")
    y = y + 14
    call prop_num(ox, y, "Created at", nint(e_spawn_t(e)), " C")
    y = y + 14
    if (e_hi_to(e) /= NONE) then
      call prop_trans(ox, y, "Melts / boils", nint(e_hi_t(e)), e_hi_to(e))
    else
      call prop_row(ox, y, "Melts / boils", "never")
    end if
    y = y + 14
    if (e_lo_to(e) /= NONE) then
      call prop_trans(ox, y, "Freezes / condenses", nint(e_lo_t(e)), e_lo_to(e))
    else
      call prop_row(ox, y, "Freezes / condenses", "never")
    end if
    y = y + 14
    if (e_flam(e) > 0) then
      call prop_num(ox, y, "Ignites at", nint(e_ign(e)), " C")
    else
      call prop_row(ox, y, "Flammable", "no")
    end if
    y = y + 14
    if (e_expl(e) > 0) then
      call prop_num(ox, y, "Blast radius", e_expl(e), " cells")
    else
      call prop_row(ox, y, "Explosive", "no")
    end if
    y = y + 14
    if (e_conducts(e)) then
      call prop_row(ox, y, "Electricity", "conductor")
    else
      call prop_row(ox, y, "Electricity", "insulator")
    end if
    y = y + 14
    call prop_num(ox, y, "On screen now", cnt(e), "")
    y = y + 20
    call etched_h(ox + 2, y - 4, 244)
    call wrap(ox + 6, y, 236, trim(e_desc(e)))
    k = 0
  end subroutine

  subroutine prop_row(ox, y, label, val)
    integer, intent(in) :: ox, y
    character(len=*), intent(in) :: label, val
    call text(ox + 6, y, label, C_SHADOW)
    call text(ox + 130, y, val, C_BLACK)
  end subroutine

  subroutine prop_num(ox, y, label, v, unit)
    integer, intent(in) :: ox, y, v
    character(len=*), intent(in) :: label, unit
    character(len=16) :: b
    integer :: n
    call itoa(v, b, n)
    call prop_row(ox, y, label, b(1:n) // unit)
  end subroutine

  subroutine prop_trans(ox, y, label, t, into)
    integer, intent(in) :: ox, y, t, into
    character(len=*), intent(in) :: label
    character(len=16) :: b
    integer :: n
    call itoa(t, b, n)
    if (into == EMPTY) then
      call prop_row(ox, y, label, b(1:n) // " C, vanishes")
    else
      call prop_row(ox, y, label, b(1:n) // " C to " // trim(e_name(into)))
    end if
  end subroutine

  ! Greedy word wrap.
  subroutine wrap(x, y, w, s)
    integer, intent(in) :: x, y, w
    character(len=*), intent(in) :: s
    integer :: i, start, last_sp, cy
    start = 1
    last_sp = 0
    cy = y
    i = 1
    do while (i <= len(s))
      if (s(i:i) == ' ') last_sp = i
      if (text_width(s(start:i)) > w .and. last_sp > start) then
        call text(x, cy, s(start:last_sp - 1), C_BLACK)
        cy = cy + LINE_H
        start = last_sp + 1
        last_sp = 0
      end if
      i = i + 1
    end do
    if (start <= len(s)) call text(x, cy, s(start:), C_BLACK)
  end subroutine

  ! ---------------------------------------------------------------- help, about, dialogs
  subroutine draw_help(ox, oy)
    integer, intent(in) :: ox, oy
    integer :: y
    call fill(ox, oy, 392, 292, C_WHITE)
    call bevel(ox, oy, 392, 292, BV_FIELD)
    y = oy + 8
    call text_bold(ox + 10, y, "Getting started", C_NAVY)
    y = y + 16
    call help_line(ox, y, "Pick an element in the Elements window, then paint on the canvas.")
    call help_line(ox, y, "Left mouse paints, right mouse erases.")
    call help_line(ox, y, "Mouse wheel or [ and ] change the brush size.")
    call help_line(ox, y, "Space pauses, . steps a single frame, Del clears everything.")
    call help_line(ox, y, "H shows the heat map, G flips gravity, M opens the monitor.")
    call help_line(ox, y, "Keys 1-9 pick favourite elements, 0 picks the eraser.")
    call help_line(ox, y, "Double-click an element to see its properties.")
    y = y + 6
    call text_bold(ox + 10, y, "Things to try", C_NAVY)
    y = y + 16
    call help_line(ox, y, "Pour water on lava: you get stone and clouds of steam.")
    call help_line(ox, y, "Paint Spark on metal. A Battery sends pulses down a wire.")
    call help_line(ox, y, "Drop Seeds on Dirt and water them. They grow into plants.")
    call help_line(ox, y, "Light a line of Gunpowder, then try Nitro and C-4.")
    call help_line(ox, y, "Liquid N2 freezes water. Heaters melt snow into rivers.")
    call help_line(ox, y, "Clone + water makes an endless waterfall.")
    call help_line(ox, y, "File > Save keeps up to three snapshots in your browser.")
    y = y + 6
    call text_bold(ox + 10, y, "Under the hood", C_NAVY)
    y = y + 16
    call help_line(ox, y, "Written in Fortran, compiled to WebAssembly with LFortran.")
    call help_line(ox, y, "JavaScript only copies Fortran's framebuffer to the screen.")
    if (button(601, ox + 160, oy + 298, 75, 23, "OK", .false.)) wopen(W_HELP) = .false.
  end subroutine

  subroutine help_line(ox, y, s)
    integer, intent(in) :: ox
    integer, intent(inout) :: y
    character(len=*), intent(in) :: s
    call fill(ox + 12, y + 3, 3, 3, C_BLACK)
    call text(ox + 20, y, s, C_BLACK)
    y = y + 13
  end subroutine

  subroutine draw_about(ox, oy)
    integer, intent(in) :: ox, oy
    integer :: y
    call art(ox + 14, oy + 14, 16, 16, IC_APP, 2)
    y = oy + 12
    call text_bold(ox + 64, y, "Particle Lab 95", C_BLACK)
    call text(ox + 64, y + 14, "Version 1.0", C_BLACK)
    call etched_h(ox + 64, y + 30, 230)
    call text(ox + 64, y + 38, "A falling-sand physics toy written in", C_BLACK)
    call text(ox + 64, y + 50, "Fortran and compiled to WebAssembly.", C_BLACK)
    call text(ox + 64, y + 66, "The physics, the pixels, the font and", C_BLACK)
    call text(ox + 64, y + 78, "every window are drawn by Fortran.", C_BLACK)
    call text(ox + 64, y + 94, "40 elements, 5 tools, 320 x 200 cells.", C_SHADOW)
    call text(ox + 64, y + 106, "Not affiliated with Microsoft.", C_SHADOW)
    if (button(701, ox + 230, oy + 150, 75, 23, "OK", .false.)) then
      wopen(W_ABOUT) = .false.
      modal_win = 0
    end if
  end subroutine

  subroutine draw_confirm(ox, oy)
    integer, intent(in) :: ox, oy
    if (confirm_dim) then
      call art(ox + 12, oy + 12, 16, 16, IC_SHUTDOWN, 2)
    else
      call art(ox + 12, oy + 12, 16, 16, IC_HELP, 2)
    end if
    call text(ox + 60, oy + 20, trim(confirm_l1), C_BLACK)
    call text(ox + 60, oy + 34, trim(confirm_l2), C_BLACK)
    if (button(801, ox + 66, oy + 70, 75, 23, "Yes", .false.)) then
      wopen(W_CONFIRM) = .false.
      modal_win = 0
      call do_action(confirm_act)
    end if
    if (button(802, ox + 150, oy + 70, 75, 23, "No", .false.)) then
      wopen(W_CONFIRM) = .false.
      modal_win = 0
    end if
  end subroutine

  subroutine draw_welcome(ox, oy)
    integer, intent(in) :: ox, oy
    integer :: i
    call text(ox + 12, oy + 10, "Welcome to", C_BLACK)
    call text_big(ox + 12, oy + 24, "Particle Lab", C_BLACK, 3)
    call text_big(ox + 205, oy + 24, "95", C_WHITE, 3)
    call text_big(ox + 204, oy + 23, "95", C_NAVY, 3)
    ! tip panel
    call fill(ox + 12, oy + 64, 300, 140, C_WHITE)
    call bevel(ox + 10, oy + 62, 304, 144, BV_FIELD)
    call fill(ox + 12, oy + 64, 50, 140, C_SHADOW)
    call art(ox + 21, oy + 76, 16, 16, IC_INFO, 2)
    call text_bold(ox + 74, oy + 78, "Did you know...", C_BLACK)
    call wrap(ox + 74, oy + 100, 230, trim(TIPS(tip_no*2 - 1)))
    call wrap(ox + 74, oy + 136, 230, trim(TIPS(tip_no*2)))
    i = 0
    if (button(901, ox + 324, oy + 62, 80, 23, "Start", .false.)) wopen(W_WELCOME) = .false.
    if (button(902, ox + 324, oy + 90, 80, 23, "Next Tip", .false.)) tip_no = mod(tip_no, NTIPS) + 1
    if (button(903, ox + 324, oy + 118, 80, 23, "Help", .false.)) call show_window(W_HELP)
    if (button(904, ox + 324, oy + 146, 80, 23, "Scenes...", .false.)) then
      call menu_open_at(M_SCENES, ox + 324, oy + 170, ox + 324, oy + 146, 80, 23)
    end if
  end subroutine

  ! ---------------------------------------------------------------- full-screen states
  subroutine checker_dim()
    integer :: x, y
    do y = 0, SH - 1
      do x = mod(y, 2), SW - 1, 2
        fb(y*SW + x) = C_BLACK
      end do
    end do
  end subroutine

  subroutine draw_boot()
    integer :: w, i, p
    call clip_reset()
    call vgradient(0, 0, SW, SH, rgb(0, 0, 60), rgb(0, 90, 150))
    call art(SW/2 - 48, 150, 16, 16, IC_APP, 6)
    w = 13*6*6
    call text_big(SW/2 - 230, 270, "Particle Lab", C_WHITE, 6)
    call text_big(SW/2 + 190, 262, "95", rgb(255, 210, 60), 6)
    call text(SW/2 - text_width("Fortran inside")/2, 340, "Fortran inside", C_FACE)
    p = (boot_frames*240)/75
    call bevel(SW/2 - 122, 380, 244, 16, BV_FIELD)
    call fill(SW/2 - 120, 382, 240, 12, C_BLACK)
    do i = 0, p - 1, 12
      call fill(SW/2 - 120 + i + 1, 383, min(10, p - i), 10, rgb(0, 160, 255))
    end do
    call text(SW/2 - text_width("Starting Particle95...")/2, 410, "Starting Particle95...", C_FACE)
  end subroutine

  subroutine draw_shutting_down()
    integer :: w
    w = text_width("Please wait while Particle95 shuts down...")
    call fill(SW/2 - w/2 - 20, SH/2 - 20, w + 40, 40, C_FACE)
    call bevel(SW/2 - w/2 - 20, SH/2 - 20, w + 40, 40, BV_WINDOW)
    call text(SW/2 - w/2, SH/2 - 4, "Please wait while Particle95 shuts down...", C_BLACK)
  end subroutine

  subroutine draw_safe_off()
    integer :: w
    call clip_reset()
    call fill(0, 0, SW, SH, C_BLACK)
    w = (text_width("It's now safe to turn off")*3)
    call text_big(SW/2 - w/2, SH/2 - 40, "It's now safe to turn off", rgb(255, 140, 0), 3)
    w = (text_width("your computer.")*3)
    call text_big(SW/2 - w/2, SH/2, "your computer.", rgb(255, 140, 0), 3)
    w = text_width("(click to restart)")
    call text(SW/2 - w/2, SH - 40, "(click to restart)", C_SHADOW)
  end subroutine

end module app

! ============================================================================
! The exported entry points. These are the only symbols the web page uses.
! ============================================================================
subroutine p95_init(rseed) bind(c, name="p95_init")
  use iso_c_binding
  use app
  implicit none
  integer(c_int32_t), value :: rseed
  call app_init(int(rseed))
end subroutine

subroutine p95_frame(x, y, buttons, wheel_delta, t, clockm) bind(c, name="p95_frame")
  use iso_c_binding
  use app
  implicit none
  integer(c_int32_t), value :: x, y, buttons, wheel_delta, t, clockm
  call app_frame(int(x), int(y), int(buttons), int(wheel_delta), int(t), int(clockm))
end subroutine

subroutine p95_key(code) bind(c, name="p95_key")
  use iso_c_binding
  use ui, only: push_key
  implicit none
  integer(c_int32_t), value :: code
  call push_key(int(code))
end subroutine

function p95_fb() result(p) bind(c, name="p95_fb")
  use iso_c_binding
  use gfx, only: fb
  implicit none
  integer(c_intptr_t) :: p
  p = transfer(c_loc(fb), p)
end function

function p95_slot_ptr(s) result(p) bind(c, name="p95_slot_ptr")
  use iso_c_binding
  use sim, only: slot
  implicit none
  integer(c_int32_t), value :: s
  integer(c_intptr_t) :: p
  p = transfer(c_loc(slot(1, s)), p)
end function

function p95_slot_bytes() result(n) bind(c, name="p95_slot_bytes")
  use iso_c_binding
  use sim, only: GW, GH
  implicit none
  integer(c_int32_t) :: n
  n = GW*GH*4
end function

! Returns the slot that was just saved (1..3) so the page can store it, or 0.
function p95_io() result(s) bind(c, name="p95_io")
  use iso_c_binding
  use app, only: io_pending
  implicit none
  integer(c_int32_t) :: s
  s = io_pending
  io_pending = 0
end function

! The page restored a saved slot into memory.
subroutine p95_slot_loaded(s) bind(c, name="p95_slot_loaded")
  use iso_c_binding
  use sim, only: slot_used
  implicit none
  integer(c_int32_t), value :: s
  if (s >= 1 .and. s <= 3) slot_used(s) = .true.
end subroutine
