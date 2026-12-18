! sim.f90 - the falling-sand physics: movement, heat, fire, electricity, reactions.
! The world is a GW x GH grid of cells; each cell holds one particle (or air).
module sim
  use elements
  implicit none

  integer, parameter :: GW = 320, GH = 200
  real, parameter :: AMBIENT = 20.0
  real, parameter :: TMIN = -273.0, TMAX = 9000.0

  ! Per-cell state. Index 0 and GW+1 / GH+1 form a wall border, so neighbours never go out of range.
  integer :: el(0:GW+1, 0:GH+1)      ! element id
  real    :: tmp(0:GW+1, 0:GH+1)     ! temperature in C
  integer :: life(0:GW+1, 0:GH+1)    ! lifetime, or spark cooldown for conductors
  integer :: ctype(0:GW+1, 0:GH+1)   ! extra: element under a spark, clone source, plant growth, ember colour
  integer :: burn(0:GW+1, 0:GH+1)    ! ticks left burning (0 = not on fire)
  integer :: shade(0:GW+1, 0:GH+1)   ! per-particle colour noise 0..15
  integer :: clk(0:GW+1, 0:GH+1)     ! tick this cell was last updated

  integer :: tick = 0
  logical :: heat_on = .true.
  integer :: gdir = 1                ! +1 = gravity pulls down the screen, -1 = up
  integer :: rs = 123456789          ! xorshift random state

  ! Statistics, refreshed by sim_stats().
  integer :: cnt(0:NE-1)
  integer :: n_parts = 0, n_burning = 0
  real :: t_max = AMBIENT, t_min = AMBIENT

  ! Save slots: one packed 32-bit word per cell (element | ctype | temperature).
  integer, parameter :: NSLOT = 3
  integer, target :: slot(GW*GH, NSLOT)
  logical :: slot_used(NSLOT) = .false.

contains

  ! ---------------------------------------------------------------- random
  integer function rnd(n)
    integer, intent(in) :: n
    rs = ieor(rs, ishft(rs, 13))
    rs = ieor(rs, ishft(rs, -17))
    rs = ieor(rs, ishft(rs, 5))
    rnd = mod(iand(rs, huge(rs)), max(1, n))
  end function

  integer function rsign()
    rsign = 1 - 2*rnd(2)
  end function

  ! ---------------------------------------------------------------- setup
  subroutine sim_init(rseed)
    integer, intent(in) :: rseed
    rs = rseed
    if (rs == 0) rs = 123456789
    call elements_init()
    call sim_clear()
  end subroutine

  subroutine sim_clear()
    integer :: x, y
    do y = 0, GH + 1
      do x = 0, GW + 1
        el(x, y) = EMPTY
        tmp(x, y) = AMBIENT
        life(x, y) = 0
        ctype(x, y) = 0
        burn(x, y) = 0
        clk(x, y) = 0
        shade(x, y) = rnd(16)
        if (x == 0 .or. y == 0 .or. x == GW + 1 .or. y == GH + 1) el(x, y) = WALL
      end do
    end do
  end subroutine

  integer function lifetime(e)
    integer, intent(in) :: e
    if (e == SPARK) then
      lifetime = 3
    else if (e_life(e) > 0) then
      lifetime = e_life(e)/2 + rnd(e_life(e))
    else
      lifetime = 0
    end if
  end function

  ! A brand new particle with its element's default temperature.
  subroutine place(x, y, e)
    integer, intent(in) :: x, y, e
    el(x, y) = e
    tmp(x, y) = e_spawn_t(e)
    life(x, y) = lifetime(e)
    ctype(x, y) = 0
    burn(x, y) = 0
    shade(x, y) = rnd(16)
    clk(x, y) = tick
  end subroutine

  ! Turn a particle into another element, keeping its temperature.
  subroutine morph(x, y, e)
    integer, intent(in) :: x, y, e
    if (e == EMPTY) then
      call kill(x, y)
      return
    end if
    el(x, y) = e
    life(x, y) = lifetime(e)
    ctype(x, y) = 0
    burn(x, y) = 0
    clk(x, y) = tick
  end subroutine

  subroutine kill(x, y)
    integer, intent(in) :: x, y
    el(x, y) = EMPTY
    life(x, y) = 0
    ctype(x, y) = 0
    burn(x, y) = 0
  end subroutine

  subroutine swap(x1, y1, x2, y2)
    integer, intent(in) :: x1, y1, x2, y2
    integer :: ti
    real :: tr
    ti = el(x1, y1); el(x1, y1) = el(x2, y2); el(x2, y2) = ti
    tr = tmp(x1, y1); tmp(x1, y1) = tmp(x2, y2); tmp(x2, y2) = tr
    ti = life(x1, y1); life(x1, y1) = life(x2, y2); life(x2, y2) = ti
    ti = ctype(x1, y1); ctype(x1, y1) = ctype(x2, y2); ctype(x2, y2) = ti
    ti = burn(x1, y1); burn(x1, y1) = burn(x2, y2); burn(x2, y2) = ti
    ti = shade(x1, y1); shade(x1, y1) = shade(x2, y2); shade(x2, y2) = ti
    clk(x1, y1) = tick
    clk(x2, y2) = tick
  end subroutine

  logical function inside(x, y)
    integer, intent(in) :: x, y
    inside = x >= 1 .and. x <= GW .and. y >= 1 .and. y <= GH
  end function

  ! Random neighbour among the 8 around (x, y).
  subroutine neighbor8(x, y, nx, ny)
    integer, intent(in) :: x, y
    integer, intent(out) :: nx, ny
    integer :: k
    k = rnd(8)
    if (k >= 4) k = k + 1           ! skip the centre (k = 4)
    nx = x + mod(k, 3) - 1
    ny = y + k/3 - 1
  end subroutine

  ! Random neighbour among the 4 orthogonal ones.
  subroutine neighbor4(x, y, nx, ny)
    integer, intent(in) :: x, y
    integer, intent(out) :: nx, ny
    select case (rnd(4))
    case (0); nx = x + 1; ny = y
    case (1); nx = x - 1; ny = y
    case (2); nx = x; ny = y + 1
    case default; nx = x; ny = y - 1
    end select
  end subroutine

  logical function is_wet(e)
    integer, intent(in) :: e
    is_wet = e == WATER .or. e == SALTWATER .or. e == SNOW .or. e == ICE .or. e == LN2 .or. e == MUD
  end function

  ! ---------------------------------------------------------------- main step
  subroutine sim_step()
    integer :: x, y, yy, i
    tick = tick + 1
    do yy = 1, GH
      if (gdir > 0) then
        y = GH + 1 - yy
      else
        y = yy
      end if
      do i = 1, GW
        if (mod(tick + y, 2) == 0) then
          x = i
        else
          x = GW + 1 - i
        end if
        if (el(x, y) == EMPTY .or. el(x, y) == WALL) cycle
        if (clk(x, y) == tick) cycle
        call update(x, y)
      end do
    end do
    if (heat_on) call heat_step()
  end subroutine

  subroutine update(x, y)
    integer, intent(in) :: x, y
    integer :: e, ne
    e = el(x, y)
    clk(x, y) = tick

    ! Phase changes and ignition driven by temperature.
    if (heat_on) then
      if (e_hi_to(e) /= NONE .and. tmp(x, y) > e_hi_t(e)) then
        if (e_latent(e) > 0 .and. rnd(max(1, e_latent(e))) /= 0) then
          tmp(x, y) = e_hi_t(e)                    ! still melting / boiling: absorbs the heat
        else
          ne = e_hi_to(e)
          if (e == SALTWATER .and. rnd(3) == 0) ne = SALT
          call morph(x, y, ne)
          return
        end if
      end if
      if (e_lo_to(e) /= NONE .and. tmp(x, y) < e_lo_t(e)) then
        if (e == STEAM) then
          if (rnd(30) == 0) then                   ! steam condenses gradually: clouds and rain
            call morph(x, y, WATER)
            return
          end if
        else if (e_latent(e) > 0 .and. rnd(max(1, e_latent(e))) /= 0) then
          tmp(x, y) = e_lo_t(e)                    ! still freezing: releases heat
        else
          call morph(x, y, e_lo_to(e))
          return
        end if
      end if
      if (e_flam(e) > 0 .and. burn(x, y) == 0 .and. tmp(x, y) > e_ign(e)) then
        call ignite(x, y)
        if (el(x, y) /= e .or. burn(x, y) == 0) return
      end if
    end if

    if (burn(x, y) > 0) then
      call do_burn(x, y)
      if (el(x, y) /= e) return
      if (e == FIREWORK) return
    end if

    if (e_conducts(e) .and. life(x, y) > 0) life(x, y) = life(x, y) - 1   ! spark cooldown

    select case (e)
    case (FIRE)
      call do_fire(x, y)
      return
    case (SMOKE)
      life(x, y) = life(x, y) - 1
      if (life(x, y) <= 0) then
        call kill(x, y)
        return
      end if
    case (EMBER)
      call do_ember(x, y)
      return
    case (SPARK)
      call do_spark(x, y)
      return
    case (WATER, SALTWATER)
      call do_water(x, y)
    case (LAVA)
      call do_lava(x, y)
    case (ACID)
      call do_acid(x, y)
    case (PLANT)
      call do_plant(x, y)
      return
    case (VINE)
      call do_vine(x, y)
      return
    case (SEED)
      call do_seed(x, y)
    case (DIRT)
      call do_dirt(x, y)
    case (CLONE)
      call do_clone(x, y)
      return
    case (VOID)
      call do_void(x, y)
      return
    case (TORCH)
      call do_torch(x, y)
      return
    case (HEATER)
      tmp(x, y) = 800.0
      return
    case (COOLER)
      tmp(x, y) = -150.0
      return
    case (BATTERY)
      call do_battery(x, y)
      return
    end select
    if (el(x, y) /= e) return

    select case (e_kind(e))
    case (K_POWDER)
      call move_powder(x, y, e)
    case (K_LIQUID)
      call move_liquid(x, y, e)
    case (K_GAS)
      call move_gas(x, y, e)
    end select
  end subroutine

  ! ---------------------------------------------------------------- movement
  ! Can a particle of element e move into a cell holding t, going with gravity?
  logical function can_sink(e, t)
    integer, intent(in) :: e, t
    if (t == EMPTY) then
      can_sink = .true.
    else if (t == e) then
      can_sink = .false.
    else
      can_sink = (e_kind(t) == K_LIQUID .or. e_kind(t) == K_GAS) .and. e_dens(t) < e_dens(e)
    end if
  end function

  ! ... and against gravity (gases rising, bubbles)?
  logical function can_rise(e, t)
    integer, intent(in) :: e, t
    if (t == EMPTY) then
      can_rise = .true.
    else if (t == e) then
      can_rise = .false.
    else
      can_rise = (e_kind(t) == K_LIQUID .or. e_kind(t) == K_GAS) .and. e_dens(t) > e_dens(e)
    end if
  end function

  subroutine move_powder(x, y, e)
    integer, intent(in) :: x, y, e
    integer :: ny, d, t
    ny = y + gdir
    t = el(x, ny)
    if (can_sink(e, t)) then
      if (e_kind(t) == K_LIQUID .and. rnd(3) == 0) return    ! sinking through liquid is slower
      call swap(x, y, x, ny)
      return
    end if
    if ((e == SNOW .or. e == ASH) .and. rnd(3) == 0) return   ! fluffy powders pile up steeply
    if (e == MUD .and. rnd(2) == 0) return
    d = rsign()
    if (can_sink(e, el(x + d, ny)) .and. can_sink(e, el(x + d, y))) then
      call swap(x, y, x + d, ny)
    else if (can_sink(e, el(x - d, ny)) .and. can_sink(e, el(x - d, y))) then
      call swap(x, y, x - d, ny)
    end if
  end subroutine

  subroutine move_liquid(x, y, e)
    integer, intent(in) :: x, y, e
    integer :: ny, d, i, last, t, pass
    ny = y + gdir
    if (can_sink(e, el(x, ny))) then
      call swap(x, y, x, ny)
      return
    end if
    d = rsign()
    if (can_sink(e, el(x + d, ny))) then
      call swap(x, y, x + d, ny)
      return
    else if (can_sink(e, el(x - d, ny))) then
      call swap(x, y, x - d, ny)
      return
    end if
    if (e == LAVA .and. rnd(3) /= 0) return                  ! lava is viscous
    do pass = 1, 2
      last = 0
      do i = 1, e_disp(e)
        t = el(x + d*i, y)
        if (t == EMPTY .or. e_kind(t) == K_GAS) then
          last = i
          if (can_sink(e, el(x + d*i, ny))) exit             ! found an edge to pour over
        else
          exit
        end if
      end do
      if (last > 0) then
        call swap(x, y, x + d*last, y)
        return
      end if
      d = -d
    end do
  end subroutine

  subroutine move_gas(x, y, e)
    integer, intent(in) :: x, y, e
    integer :: ny, dx
    ny = y - gdir
    dx = rnd(3) - 1
    if (rnd(8) /= 0 .and. can_rise(e, el(x + dx, ny))) then
      call swap(x, y, x + dx, ny)
      return
    end if
    dx = rsign()
    if (el(x + dx, y) == EMPTY .or. (e_kind(el(x + dx, y)) == K_GAS .and. el(x + dx, y) /= e)) then
      if (rnd(2) == 0) call swap(x, y, x + dx, y)
    end if
  end subroutine

  ! ---------------------------------------------------------------- fire
  subroutine ignite(x, y)
    integer, intent(in) :: x, y
    integer :: e
    e = el(x, y)
    if (e_flam(e) <= 0 .or. burn(x, y) > 0) return
    if (e_expl(e) > 0) then
      call explode(x, y, e_expl(e))
      return
    end if
    if (e == METHANE) then
      call morph(x, y, FIRE)
      tmp(x, y) = 1000.0
      return
    end if
    burn(x, y) = e_burn(e) + rnd(e_burn(e)/2 + 1)
    if (e == FIREWORK) ctype(x, y) = rnd(6)
  end subroutine

  subroutine do_burn(x, y)
    integer, intent(in) :: x, y
    integer :: e, nx, ny, nb
    e = el(x, y)
    if (e == FIREWORK) then
      call do_firework(x, y)
      return
    end if
    burn(x, y) = burn(x, y) - 1
    tmp(x, y) = max(tmp(x, y), e_burn_t(e))

    call neighbor8(x, y, nx, ny)
    nb = el(nx, ny)
    if (is_wet(nb)) then                         ! doused
      burn(x, y) = 0
      tmp(x, y) = min(tmp(x, y), 100.0)
      if ((nb == WATER .or. nb == SALTWATER) .and. rnd(3) == 0) call morph(nx, ny, STEAM)
      return
    end if
    if (e_flam(nb) > 0 .and. burn(nx, ny) == 0 .and. rnd(1000) < e_flam(nb)) call ignite(nx, ny)

    nx = x + rnd(3) - 1                          ! flames lick upward
    ny = y - gdir
    if (el(nx, ny) == EMPTY .and. rnd(3) == 0) then
      call place(nx, ny, FIRE)
      life(nx, ny) = 6 + rnd(14)
    end if

    if (burn(x, y) <= 0) then
      burn(x, y) = 0
      if (rnd(100) < 40) then
        call morph(x, y, e_burnto(e))
      else if (rnd(2) == 0) then
        call place(x, y, SMOKE)
      else
        call kill(x, y)
      end if
    end if
  end subroutine

  subroutine do_fire(x, y)
    integer, intent(in) :: x, y
    integer :: nx, ny, nb, dx
    life(x, y) = life(x, y) - 1
    if (life(x, y) <= 0) then
      if (rnd(4) == 0) then
        call place(x, y, SMOKE)
      else
        call kill(x, y)
      end if
      return
    end if
    tmp(x, y) = max(tmp(x, y), 600.0)

    call neighbor8(x, y, nx, ny)
    nb = el(nx, ny)
    if (is_wet(nb)) then
      if ((nb == WATER .or. nb == SALTWATER) .and. rnd(3) == 0) call morph(nx, ny, STEAM)
      call place(x, y, SMOKE)
      return
    end if
    if (e_flam(nb) > 0 .and. burn(nx, ny) == 0 .and. rnd(1000) < e_flam(nb)) call ignite(nx, ny)
    if (nb /= WALL) tmp(nx, ny) = min(tmp(nx, ny) + 6.0, 1200.0)

    dx = rnd(3) - 1
    ny = y - gdir
    if (el(x + dx, ny) == EMPTY .and. rnd(10) < 8) then
      call swap(x, y, x + dx, ny)
    else if (el(x + dx, y) == EMPTY) then
      call swap(x, y, x + dx, y)
    end if
  end subroutine

  subroutine explode(cx, cy, r)
    integer, intent(in) :: cx, cy, r
    integer :: dx, dy, x, y, e, r2, d2
    real :: heat
    call morph(cx, cy, FIRE)                     ! so it cannot go off twice
    r2 = r*r
    do dy = -r, r
      do dx = -r, r
        d2 = dx*dx + dy*dy
        if (d2 > r2) cycle
        x = cx + dx
        y = cy + dy
        if (.not. inside(x, y)) cycle
        e = el(x, y)
        heat = 500.0 + 1500.0*real(r2 - d2)/real(r2)
        if (e_sturdy(e)) then
          tmp(x, y) = max(tmp(x, y), heat*0.5)
          cycle
        end if
        if (e_expl(e) > 0) then                  ! neighbours go off a moment later: chain reaction
          tmp(x, y) = max(tmp(x, y), heat)
          cycle
        end if
        if (e_kind(e) == K_SOLID .and. 2*d2 > r2 .and. rnd(2) == 0) then
          tmp(x, y) = max(tmp(x, y), heat)
          cycle
        end if
        if (rnd(2) == 0) then
          call place(x, y, FIRE)
          life(x, y) = 5 + rnd(25)
        else
          call kill(x, y)
        end if
        tmp(x, y) = max(tmp(x, y), heat)
      end do
    end do
    call fling(cx, cy, r)
  end subroutine

  ! Throw loose particles just outside the blast outward.
  subroutine fling(cx, cy, r)
    integer, intent(in) :: cx, cy, r
    integer :: k, x, y, dx, dy, tx, ty, s, e
    do k = 1, 6*r
      dx = rnd(2*r + 5) - r - 2
      dy = rnd(2*r + 5) - r - 2
      x = cx + dx
      y = cy + dy
      if (.not. inside(x, y)) cycle
      e = el(x, y)
      if (e == EMPTY .or. (e_kind(e) /= K_POWDER .and. e_kind(e) /= K_LIQUID)) cycle
      do s = 1, 3 + rnd(4)
        tx = x + sign(1, dx)*min(1, abs(dx))
        ty = y + sign(1, dy)*min(1, abs(dy))
        if (.not. inside(tx, ty)) exit
        if (el(tx, ty) /= EMPTY .and. el(tx, ty) /= FIRE) exit
        call swap(x, y, tx, ty)
        x = tx
        y = ty
      end do
    end do
  end subroutine

  ! A lit firework flies against gravity, then bursts into coloured embers.
  subroutine do_firework(x, y)
    integer, intent(in) :: x, y
    integer :: cx, cy, k, ny, t
    cx = x
    cy = y
    burn(cx, cy) = burn(cx, cy) - 1
    do k = 1, 2
      ny = cy - gdir
      t = el(cx, ny)
      if (burn(cx, cy) > 0 .and. (t == EMPTY .or. e_kind(t) == K_GAS)) then
        call swap(cx, cy, cx, ny)
        if (rnd(2) == 0 .and. el(cx, cy) == EMPTY) then
          call place(cx, cy, FIRE)
          life(cx, cy) = 4 + rnd(6)
        end if
        cy = ny
      else
        burn(cx, cy) = 0
        exit
      end if
    end do
    if (burn(cx, cy) <= 0) call burst(cx, cy, ctype(cx, cy))
  end subroutine

  subroutine burst(cx, cy, col)
    integer, intent(in) :: cx, cy, col
    integer :: k, dx, dy, x, y, r
    call kill(cx, cy)
    r = 9 + rnd(6)
    do k = 1, 90
      dx = rnd(2*r + 1) - r
      dy = rnd(2*r + 1) - r
      if (dx*dx + dy*dy > r*r) cycle
      x = cx + dx
      y = cy + dy
      if (.not. inside(x, y)) cycle
      if (el(x, y) /= EMPTY) cycle
      call place(x, y, EMBER)
      ctype(x, y) = col
      if (rnd(4) == 0) ctype(x, y) = rnd(6)
    end do
  end subroutine

  subroutine do_ember(x, y)
    integer, intent(in) :: x, y
    integer :: nx, ny, dx
    life(x, y) = life(x, y) - 1
    if (life(x, y) <= 0) then
      call kill(x, y)
      return
    end if
    call neighbor8(x, y, nx, ny)
    if (e_flam(el(nx, ny)) > 0 .and. el(nx, ny) /= FIREWORK .and. rnd(20) == 0) call ignite(nx, ny)
    if (rnd(3) /= 0) return
    dx = rnd(3) - 1
    ny = y + gdir
    if (rnd(3) == 0) ny = y
    if (el(x + dx, ny) == EMPTY) call swap(x, y, x + dx, ny)
  end subroutine

  ! ---------------------------------------------------------------- electricity
  subroutine do_spark(x, y)
    integer, intent(in) :: x, y
    integer :: dx, dy, nx, ny, nb
    life(x, y) = life(x, y) - 1
    tmp(x, y) = tmp(x, y) + 1.5                  ! current heats the wire
    do dy = -1, 1
      do dx = -1, 1
        if (dx == 0 .and. dy == 0) cycle
        nx = x + dx
        ny = y + dy
        nb = el(nx, ny)
        if (e_conducts(nb) .and. life(nx, ny) == 0) then
          el(nx, ny) = SPARK
          ctype(nx, ny) = nb
          life(nx, ny) = 3
          clk(nx, ny) = tick
        else if (e_flam(nb) > 0 .and. burn(nx, ny) == 0) then
          if (e_expl(nb) > 0 .or. rnd(8) == 0) call ignite(nx, ny)
        end if
      end do
    end do
    if (life(x, y) <= 0) then
      if (ctype(x, y) == EMPTY) then
        call kill(x, y)
      else
        el(x, y) = ctype(x, y)
        ctype(x, y) = 0
        life(x, y) = 6                           ! cooldown so the pulse travels one way
      end if
    end if
  end subroutine

  subroutine do_battery(x, y)
    integer, intent(in) :: x, y
    integer :: k, nx, ny, nb
    if (mod(tick, 8) /= 0) return
    do k = 0, 3
      select case (k)
      case (0); nx = x + 1; ny = y
      case (1); nx = x - 1; ny = y
      case (2); nx = x; ny = y + 1
      case default; nx = x; ny = y - 1
      end select
      nb = el(nx, ny)
      if (e_conducts(nb) .and. life(nx, ny) == 0) then
        el(nx, ny) = SPARK
        ctype(nx, ny) = nb
        life(nx, ny) = 3
        clk(nx, ny) = tick
      end if
    end do
  end subroutine

  ! ---------------------------------------------------------------- reactions
  subroutine do_water(x, y)
    integer, intent(in) :: x, y
    integer :: nx, ny, nb
    call neighbor4(x, y, nx, ny)
    nb = el(nx, ny)
    if (nb == SALT .and. el(x, y) == WATER .and. rnd(15) == 0) then
      call morph(x, y, SALTWATER)
      call kill(nx, ny)
    end if
  end subroutine

  subroutine do_lava(x, y)
    integer, intent(in) :: x, y
    integer :: nx, ny, nb
    call neighbor8(x, y, nx, ny)
    nb = el(nx, ny)
    select case (nb)
    case (WATER, SALTWATER)
      if (rnd(2) == 0) then
        call morph(x, y, STONE)
        tmp(x, y) = 600.0
      end if
      call morph(nx, ny, STEAM)
      tmp(nx, ny) = 150.0
    case (ICE, SNOW)
      call morph(nx, ny, WATER)
      tmp(nx, ny) = 60.0
    case default
      if (e_flam(nb) > 0 .and. burn(nx, ny) == 0 .and. rnd(6) == 0) call ignite(nx, ny)
    end select
  end subroutine

  subroutine do_acid(x, y)
    integer, intent(in) :: x, y
    integer :: nx, ny, nb
    call neighbor8(x, y, nx, ny)
    nb = el(nx, ny)
    if (nb == EMPTY .or. nb == ACID .or. e_sturdy(nb) .or. e_kind(nb) == K_GAS) return
    if (rnd(8) /= 0) return
    if (rnd(4) == 0) then
      call place(nx, ny, SMOKE)
      life(nx, ny) = 40 + rnd(40)
    else
      call kill(nx, ny)
    end if
    if (rnd(3) == 0) call kill(x, y)               ! acid is used up as it eats
  end subroutine

  subroutine do_plant(x, y)
    integer, intent(in) :: x, y
    integer :: nx, ny, nb, k
    call neighbor4(x, y, nx, ny)
    nb = el(nx, ny)
    if (nb == WATER .and. rnd(25) == 0) then       ! drinks water and grows into it
      call morph(nx, ny, PLANT)
      return
    end if
    if (ctype(x, y) > 0 .and. rnd(5) == 0) then    ! a sprouting stalk from a seed
      nx = x + rnd(3) - 1
      if (rnd(3) /= 0) nx = x
      ny = y - gdir
      if (el(nx, ny) == EMPTY) then
        call place(nx, ny, PLANT)
        ctype(nx, ny) = ctype(x, y) - 1
        if (ctype(nx, ny) == 0) then             ! top of the stalk: a little crown of leaves
          do k = -2, 2
            if (el(nx + k, ny) == EMPTY) call place(nx + k, ny, PLANT)
            if (abs(k) < 2 .and. el(nx + k, ny - gdir) == EMPTY) call place(nx + k, ny - gdir, PLANT)
          end do
        end if
      end if
      ctype(x, y) = 0
    end if
  end subroutine

  subroutine do_vine(x, y)
    integer, intent(in) :: x, y
    integer :: nx, ny, k, s, a
    if (rnd(60) /= 0) return
    call neighbor8(x, y, nx, ny)
    if (.not. inside(nx, ny)) return
    if (el(nx, ny) /= EMPTY) return
    s = 0
    do k = 0, 3
      select case (k)
      case (0); a = el(nx + 1, ny)
      case (1); a = el(nx - 1, ny)
      case (2); a = el(nx, ny + 1)
      case default; a = el(nx, ny - 1)
      end select
      if (a == WALL .or. a == WOOD .or. a == ROCK .or. a == STONE .or. a == METAL .or. a == DIRT .or. a == GLASS) s = s + 1
      if (a == VINE) s = s - 1
    end do
    if (s > 0) call place(nx, ny, VINE)
  end subroutine

  subroutine do_seed(x, y)
    integer, intent(in) :: x, y
    integer :: nx, ny, nb
    if (el(x, y + gdir) == EMPTY) return          ! still falling
    call neighbor8(x, y, nx, ny)
    nb = el(nx, ny)
    if ((nb == WATER .or. nb == MUD) .and. rnd(10) == 0) then
      call morph(x, y, PLANT)
      ctype(x, y) = 12 + rnd(25)                 ! how tall it will grow
      if (nb == WATER) call kill(nx, ny)
    end if
  end subroutine

  subroutine do_dirt(x, y)
    integer, intent(in) :: x, y
    integer :: nx, ny
    call neighbor4(x, y, nx, ny)
    if (el(nx, ny) == WATER .and. rnd(20) == 0) then
      call morph(x, y, MUD)
      call kill(nx, ny)
    end if
  end subroutine

  subroutine do_clone(x, y)
    integer, intent(in) :: x, y
    integer :: nx, ny, nb
    call neighbor8(x, y, nx, ny)
    nb = el(nx, ny)
    if (ctype(x, y) == 0) then
      if (nb /= EMPTY .and. nb /= CLONE .and. nb /= WALL .and. nb /= VOID .and. nb /= SPARK) ctype(x, y) = nb
    else if (nb == EMPTY .and. inside(nx, ny) .and. rnd(2) == 0) then
      call place(nx, ny, ctype(x, y))
    end if
  end subroutine

  subroutine do_void(x, y)
    integer, intent(in) :: x, y
    integer :: dx, dy, nb
    do dy = -1, 1
      do dx = -1, 1
        nb = el(x + dx, y + dy)
        if (nb /= EMPTY .and. nb /= WALL .and. nb /= VOID .and. nb /= CLONE) call kill(x + dx, y + dy)
      end do
    end do
  end subroutine

  subroutine do_torch(x, y)
    integer, intent(in) :: x, y
    integer :: nx, ny
    tmp(x, y) = 900.0
    nx = x + rnd(3) - 1
    ny = y - gdir
    if (el(nx, ny) == EMPTY .and. rnd(2) == 0) then
      call place(nx, ny, FIRE)
      life(nx, ny) = 8 + rnd(16)
    end if
  end subroutine

  ! ---------------------------------------------------------------- heat
  ! Heat flows between neighbours in proportion to the weaker conductor; air relaxes to room temperature.
  subroutine heat_step()
    integer :: x, y, a
    real :: ka, k, f
    do y = 1, GH
      do x = 1, GW
        a = el(x, y)
        ka = e_cond(a)
        if (ka <= 0.0) cycle
        if (x < GW) then
          k = min(ka, e_cond(el(x + 1, y)))
          if (k > 0.0) then
            f = (tmp(x, y) - tmp(x + 1, y))*k*0.2
            tmp(x, y) = tmp(x, y) - f
            tmp(x + 1, y) = tmp(x + 1, y) + f
          end if
        end if
        if (y < GH) then
          k = min(ka, e_cond(el(x, y + 1)))
          if (k > 0.0) then
            f = (tmp(x, y) - tmp(x, y + 1))*k*0.2
            tmp(x, y) = tmp(x, y) - f
            tmp(x, y + 1) = tmp(x, y + 1) + f
          end if
        end if
        if (a == EMPTY) tmp(x, y) = tmp(x, y) + (AMBIENT - tmp(x, y))*0.01
      end do
    end do
  end subroutine

  ! ---------------------------------------------------------------- statistics
  subroutine sim_stats()
    integer :: x, y, e
    cnt = 0
    n_burning = 0
    t_max = -1.0e9
    t_min = 1.0e9
    do y = 1, GH
      do x = 1, GW
        e = el(x, y)
        cnt(e) = cnt(e) + 1
        if (e == FIRE .or. burn(x, y) > 0) n_burning = n_burning + 1
        if (e /= EMPTY) then
          t_max = max(t_max, tmp(x, y))
          t_min = min(t_min, tmp(x, y))
        end if
      end do
    end do
    n_parts = GW*GH - cnt(EMPTY)
    if (n_parts == 0) then
      t_max = AMBIENT
      t_min = AMBIENT
    end if
  end subroutine

  ! ---------------------------------------------------------------- user tools
  ! Apply the selected element or tool to one cell.
  subroutine apply_cell(x, y, sel, replace)
    integer, intent(in) :: x, y, sel
    logical, intent(in) :: replace
    integer :: e
    if (.not. inside(x, y)) return
    e = el(x, y)
    if (sel >= 1) then
      if (sel == SPARK) then
        if (e_conducts(e) .and. life(x, y) == 0) then
          el(x, y) = SPARK
          ctype(x, y) = e
          life(x, y) = 3
        else if (e == EMPTY) then
          call place(x, y, SPARK)
        end if
        return
      end if
      if (e == EMPTY .or. (replace .and. e /= sel)) call place(x, y, sel)
      return
    end if
    select case (sel)
    case (T_ERASE)
      call kill(x, y)
      tmp(x, y) = AMBIENT
    case (T_HEAT)
      tmp(x, y) = min(TMAX, tmp(x, y) + 12.0)
    case (T_COOL)
      tmp(x, y) = max(TMIN, tmp(x, y) - 12.0)
    end select
  end subroutine

  ! shape: 1 = circle, 2 = square, 3 = spray
  subroutine paint(cx, cy, r, shape, sel, replace)
    integer, intent(in) :: cx, cy, r, shape, sel
    logical, intent(in) :: replace
    integer :: dx, dy, k
    do dy = -r, r
      do dx = -r, r
        if (shape /= 2 .and. dx*dx + dy*dy > r*r + r) cycle
        if (shape == 3 .and. rnd(14) /= 0) cycle
        if (sel > 0 .and. shape /= 3) then
          k = e_kind(sel)
          if ((k == K_POWDER .or. k == K_LIQUID .or. k == K_GAS) .and. rnd(3) == 0 .and. r > 0) cycle
        end if
        call apply_cell(cx + dx, cy + dy, sel, replace)
      end do
    end do
  end subroutine

  ! Shove loose particles under the brush one cell in direction (sx, sy).
  subroutine push(cx, cy, r, sx, sy)
    integer, intent(in) :: cx, cy, r, sx, sy
    integer :: i, j, dx, dy, x, y, e, tx, ty
    do j = -r, r
      dy = j
      if (sy > 0) dy = -j                       ! start with the cells furthest along the push
      do i = -r, r
        dx = i
        if (sx > 0) dx = -i
        if (dx*dx + dy*dy > r*r + r) cycle
        x = cx + dx
        y = cy + dy
        if (.not. inside(x, y)) cycle
        e = el(x, y)
        if (e == EMPTY .or. e_kind(e) == K_SOLID) cycle
        tx = x + sx
        ty = y + sy
        if (.not. inside(tx, ty)) cycle
        if (el(tx, ty) == EMPTY .or. (e_kind(el(tx, ty)) == K_GAS .and. e_kind(e) /= K_GAS)) call swap(x, y, tx, ty)
      end do
    end do
  end subroutine

  ! Remove every particle of one element (Edit > Delete All Of).
  subroutine remove_element(e)
    integer, intent(in) :: e
    integer :: x, y
    do y = 1, GH
      do x = 1, GW
        if (el(x, y) == e) call kill(x, y)
      end do
    end do
  end subroutine

  subroutine reset_temps()
    integer :: x, y
    do y = 1, GH
      do x = 1, GW
        tmp(x, y) = e_spawn_t(el(x, y))
        if (el(x, y) == EMPTY) tmp(x, y) = AMBIENT
      end do
    end do
  end subroutine

  ! ---------------------------------------------------------------- save slots
  subroutine save_slot(s)
    integer, intent(in) :: s
    integer :: x, y, i, t
    i = 0
    do y = 1, GH
      do x = 1, GW
        i = i + 1
        t = max(0, min(65535, nint(tmp(x, y)) + 400))
        slot(i, s) = ior(ior(el(x, y), ishft(iand(ctype(x, y), 255), 8)), ishft(t, 16))
      end do
    end do
    slot_used(s) = .true.
  end subroutine

  subroutine load_slot(s)
    integer, intent(in) :: s
    integer :: x, y, i, v, e
    if (.not. slot_used(s)) return
    call sim_clear()
    i = 0
    do y = 1, GH
      do x = 1, GW
        i = i + 1
        v = slot(i, s)
        e = iand(v, 255)
        if (e < 0 .or. e >= NE) e = EMPTY
        el(x, y) = e
        ctype(x, y) = iand(ishft(v, -8), 255)
        tmp(x, y) = real(iand(ishft(v, -16), 65535) - 400)
        life(x, y) = lifetime(e)
      end do
    end do
  end subroutine

  ! ---------------------------------------------------------------- scene helpers
  subroutine fill_box(x0, y0, x1, y1, e)
    integer, intent(in) :: x0, y0, x1, y1, e
    integer :: x, y
    do y = max(1, y0), min(GH, y1)
      do x = max(1, x0), min(GW, x1)
        call place(x, y, e)
      end do
    end do
  end subroutine

  subroutine fill_disc(cx, cy, r, e)
    integer, intent(in) :: cx, cy, r, e
    integer :: dx, dy
    do dy = -r, r
      do dx = -r, r
        if (dx*dx + dy*dy <= r*r .and. inside(cx + dx, cy + dy)) call place(cx + dx, cy + dy, e)
      end do
    end do
  end subroutine

  ! A sloped hill: column x is filled from the floor up to a height that falls off from the peak.
  subroutine fill_hill(xc, half, height, e)
    integer, intent(in) :: xc, half, height, e
    integer :: x, h
    do x = xc - half, xc + half
      h = height - (abs(x - xc)*height)/half + rnd(3)
      if (h > 0) call fill_box(x, GH - h + 1, x, GH, e)
    end do
  end subroutine

  subroutine scene(n)
    integer, intent(in) :: n
    integer :: x, i
    call sim_clear()
    gdir = 1
    select case (n)
    case (1)   ! Volcano: a stone mountain with a lava chamber, a lake and snow
      call fill_hill(150, 120, 110, ROCK)
      call fill_hill(150, 60, 60, DIRT)
      call fill_disc(150, 172, 20, LAVA)        ! magma chamber
      call fill_box(146, 96, 154, 172, LAVA)    ! vent
      call fill_box(140, 80, 160, 101, EMPTY)   ! the crater
      call fill_box(146, 96, 154, 101, LAVA)
      call fill_box(149, 86, 151, 87, CLONE)    ! the eruption: a lava fountain above the crater
      do i = 149, 151
        ctype(i, 86) = LAVA
        ctype(i, 87) = LAVA
      end do
      do x = 120, 180                           ! the rock around the vent is already hot
        do i = 85, GH
          if (el(x, i) == ROCK .and. abs(x - 150) < 30 - (i - 85)/8) tmp(x, i) = 1000.0
        end do
      end do
      call fill_box(270, 160, 320, GH, WATER)
      call fill_box(255, 150, 268, GH, ROCK)
      call fill_box(1, 185, 30, GH, SAND)
    case (2)   ! Garden: soil, a pond, seeds, a waterfall and vines on a trellis
      call fill_box(1, 170, GW, GH, DIRT)
      call fill_box(200, 175, 300, GH, WATER)
      call fill_box(196, 170, 199, GH, STONE)
      call fill_box(301, 170, 304, GH, STONE)
      call fill_box(20, 20, 90, 24, WALL)
      call fill_box(86, 10, 90, 19, CLONE)
      do i = 86, 90                          ! prime the clone so the waterfall runs from the start
        ctype(i, 19) = WATER
      end do
      call fill_box(40, 168, 180, 169, SEED)
      do i = 0, 5                            ! a few seeds that have already sprouted
        x = 50 + i*24
        call place(x, 167, PLANT)
        ctype(x, 167) = 14 + rnd(24)
      end do
      do x = 230, 280, 10
        call fill_box(x, 60, x + 1, 160, WOOD)
      end do
      call fill_box(230, 60, 281, 61, WOOD)
      call place(232, 159, VINE)
      call place(272, 159, VINE)
      call fill_box(5, 168, 10, 169, PLANT)
    case (3)   ! Demolition: a tower full of explosives and a gunpowder fuse leading to a torch
      call fill_box(1, 190, GW, GH, STONE)
      call fill_box(180, 60, 186, 189, WOOD)
      call fill_box(254, 60, 260, 189, WOOD)
      do i = 0, 4
        call fill_box(180, 60 + i*26, 260, 62 + i*26, METAL)
      end do
      call fill_box(200, 150, 240, 160, C4)
      call fill_box(195, 100, 245, 110, GUNPOWDER)
      call fill_box(205, 70, 235, 80, NITRO)
      call fill_box(10, 186, 180, 189, GUNPOWDER)
      call fill_box(5, 170, 8, 189, WALL)
      call fill_box(20, 120, 60, 130, METHANE)
    case (4)   ! Circuit: a battery driving a wire through ice, salt water and a gunpowder trap
      call fill_box(1, 190, GW, GH, WALL)
      call fill_box(20, 100, 30, 110, BATTERY)
      call fill_box(31, 104, 300, 105, METAL)
      call fill_box(300, 104, 301, 180, METAL)
      call fill_box(100, 80, 130, 103, ICE)
      call fill_box(100, 106, 130, 125, ICE)
      call fill_box(160, 106, 162, 140, GLASS)
      call fill_box(220, 106, 222, 140, GLASS)
      call fill_box(160, 141, 222, 143, GLASS)
      call fill_box(163, 106, 219, 140, SALTWATER)
      call fill_box(280, 181, 320, 189, GUNPOWDER)
      call fill_box(40, 150, 140, 189, MERCURY)
      call fill_box(36, 140, 39, 189, GLASS)
      call fill_box(141, 140, 144, 189, GLASS)
    case (5)   ! Fire and Ice: lava on the left, liquid nitrogen on the right, metal bridge between
      call fill_box(1, 150, GW, GH, WALL)
      call fill_box(155, 60, 165, 149, WALL)
      call fill_box(10, 100, 150, 149, LAVA)
      call fill_box(170, 110, 310, 149, LN2)
      call fill_box(140, 90, 180, 95, METAL)
      call fill_box(60, 20, 260, 40, SNOW)
      call fill_box(200, 70, 260, 100, WATER)
      call fill_box(30, 60, 80, 80, WOOD)
    case (6)   ! Fireworks night
      call fill_box(1, 190, GW, GH, STONE)
      call fill_box(6, 189, 312, 189, PLANT)          ! a slow fuse
      do i = 0, 9
        x = 20 + i*30
        call fill_box(x, 180, x + 2, 189, FIREWORK)
      end do
      call place(4, 189, TORCH)
    end select
  end subroutine

end module sim
