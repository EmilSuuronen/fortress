! test_sim.f90 - physics checks, run natively with gfortran (see tests/run.sh).
! Each test sets up a tiny experiment, runs the simulation and checks the outcome.
program test_sim
  use sim
  implicit none
  integer :: fails = 0

  call sim_init(42)

  call t_sand_falls()
  call t_water_floats_oil()
  call t_lava_water()
  call t_boiling()
  call t_freezing()
  call t_gunpowder_chain()
  call t_electricity()
  call t_seed_grows()
  call t_fireworks()
  call t_clone()
  call t_acid()
  call t_salt_dissolves()
  call t_wood_burns()
  call t_reverse_gravity()
  call t_save_load()
  call t_scenes_run()

  if (fails == 0) then
    print '(a)', 'ALL TESTS PASSED'
  else
    print '(i0,a)', fails, ' TEST(S) FAILED'
    error stop 1
  end if

contains

  subroutine check(ok, name)
    logical, intent(in) :: ok
    character(len=*), intent(in) :: name
    if (ok) then
      print '(a,a)', 'ok    ', name
    else
      print '(a,a)', 'FAIL  ', name
      fails = fails + 1
    end if
  end subroutine

  subroutine run(n)
    integer, intent(in) :: n
    integer :: i
    do i = 1, n
      call sim_step()
    end do
    call sim_stats()
  end subroutine

  integer function count_in_rows(e, y0, y1)
    integer, intent(in) :: e, y0, y1
    integer :: x, y
    count_in_rows = 0
    do y = y0, y1
      do x = 1, GW
        if (el(x, y) == e) count_in_rows = count_in_rows + 1
      end do
    end do
  end function

  subroutine t_sand_falls()
    call sim_clear()
    call fill_box(100, 10, 119, 19, SAND)
    call run(400)
    call check(cnt(SAND) == 200, 'sand is conserved')
    call check(count_in_rows(SAND, GH - 15, GH) == 200, 'sand settles on the floor')
  end subroutine

  subroutine t_water_floats_oil()
    call sim_clear()
    call fill_box(100, 150, 140, 199, WALL)
    call fill_box(1, 100, 99, 120, WATER)
    call fill_box(1, 60, 99, 80, OIL)
    call fill_box(1, 150, 99, 199, EMPTY)
    call run(600)
    call check(count_in_rows(OIL, 1, GH) > 0 .and. avg_y(OIL) < avg_y(WATER), 'oil floats on water')
  end subroutine

  real function avg_y(e)
    integer, intent(in) :: e
    integer :: x, y, n
    avg_y = 0.0
    n = 0
    do y = 1, GH
      do x = 1, GW
        if (el(x, y) == e) then
          avg_y = avg_y + y
          n = n + 1
        end if
      end do
    end do
    if (n > 0) avg_y = avg_y/n
  end function

  subroutine t_lava_water()
    call sim_clear()
    call fill_box(100, 150, 140, GH, WATER)
    call fill_box(110, 100, 130, 120, LAVA)
    call run(300)
    call check(cnt(STONE) > 20, 'lava meets water: stone forms')
    call check(cnt(WATER) < 41*51, 'lava meets water: water boils away')
  end subroutine

  subroutine t_boiling()
    call sim_clear()
    call fill_box(100, 180, 140, GH, WATER)
    call fill_box(100, GH, 140, GH, HEATER)
    call run(1500)
    call check(cnt(STEAM) > 0 .or. cnt(WATER) < 40*20, 'heater boils water into steam')
  end subroutine

  subroutine t_freezing()
    call sim_clear()
    call fill_box(100, 180, 140, GH, WATER)
    call fill_box(100, 170, 140, 175, LN2)
    call run(600)
    call check(cnt(ICE) > 50, 'liquid nitrogen freezes water')
  end subroutine

  subroutine t_gunpowder_chain()
    call sim_clear()
    call fill_box(50, 150, 250, 160, GUNPOWDER)
    call fill_box(50, 161, 250, GH, WALL)
    call place(49, 155, FIRE)
    tmp(50, 155) = 500.0
    call run(400)
    call check(cnt(GUNPOWDER) < 100, 'gunpowder burns in a chain reaction')
  end subroutine

  subroutine t_electricity()
    integer :: i, far
    call sim_clear()
    call fill_box(20, 100, 22, 102, BATTERY)
    call fill_box(23, 101, 200, 101, METAL)
    far = 0
    do i = 1, 400
      call sim_step()
      if (el(200, 101) == SPARK) far = far + 1
    end do
    call check(far > 0, 'battery current reaches the end of a wire')
  end subroutine

  subroutine t_seed_grows()
    call sim_clear()
    call fill_box(1, 190, GW, GH, DIRT)
    call fill_box(100, 180, 140, 185, SEED)
    call fill_box(100, 170, 140, 175, WATER)
    call run(1500)
    call check(cnt(PLANT) > 60, 'watered seeds grow into plants')
  end subroutine

  subroutine t_fireworks()
    integer :: i, embers
    call sim_clear()
    call fill_box(150, 190, 152, GH, FIREWORK)
    call place(151, 189, FIRE)
    tmp(151, 190) = 400.0
    embers = 0
    do i = 1, 400
      call sim_step()
      if (mod(i, 10) == 0) then
        call sim_stats()
        embers = max(embers, cnt(EMBER))
      end if
    end do
    call check(embers > 20, 'fireworks burst into embers')
  end subroutine

  subroutine t_clone()
    call sim_clear()
    call fill_box(100, 50, 104, 52, CLONE)
    call place(102, 49, SAND)
    call run(300)
    call check(cnt(SAND) > 100, 'clone copies the first thing it touches')
  end subroutine

  subroutine t_acid()
    integer :: before
    call sim_clear()
    call fill_box(100, 150, 160, GH, STONE)
    call run(50)
    before = cnt(STONE)
    call fill_box(110, 120, 150, 140, ACID)
    call run(600)
    call check(cnt(STONE) < before - 50, 'acid eats stone')
    call fill_box(1, 1, GW, GH, EMPTY)
  end subroutine

  subroutine t_salt_dissolves()
    call sim_clear()
    call fill_box(100, 170, 160, GH, WATER)
    call fill_box(120, 150, 140, 155, SALT)
    call run(800)
    call check(cnt(SALTWATER) > 20, 'salt dissolves into salt water')
  end subroutine

  subroutine t_wood_burns()
    call sim_clear()
    call fill_box(100, 150, 160, 160, WOOD)
    call place(130, 149, FIRE)
    tmp(130, 150) = 400.0
    call run(3000)
    call check(cnt(WOOD) < 300, 'wood burns down')
    call check(cnt(ASH) > 0, 'burnt wood leaves ash')
  end subroutine

  subroutine t_reverse_gravity()
    call sim_clear()
    gdir = -1
    call fill_box(100, 150, 110, 160, SAND)
    call run(400)
    call check(count_in_rows(SAND, 1, 15) == 121, 'reversed gravity sends sand to the ceiling')
    gdir = 1
  end subroutine

  subroutine t_save_load()
    integer :: snap(GW, GH), x, y, diff
    call scene(1)
    call run(10)
    call save_slot(2)
    snap = el(1:GW, 1:GH)
    call sim_clear()
    call load_slot(2)
    diff = 0
    do y = 1, GH
      do x = 1, GW
        if (el(x, y) /= snap(x, y)) diff = diff + 1
      end do
    end do
    call check(diff == 0, 'save and load slot round-trips the grid')
  end subroutine

  subroutine t_scenes_run()
    integer :: s
    logical :: ok
    ok = .true.
    do s = 1, 6
      call scene(s)
      call run(500)
      if (n_parts <= 0) ok = .false.
    end do
    call check(ok, 'all six scenes run for 500 ticks')
  end subroutine

end program test_sim
