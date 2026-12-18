! elements.f90 - the periodic table of Particle Lab 95.
! Every element is one row of properties; the simulation reads only these tables.
module elements
  use gfx, only: rgb
  implicit none

  ! ---- element ids -------------------------------------------------------
  integer, parameter :: EMPTY = 0, WALL = 1, SAND = 2, STONE = 3, SALT = 4, SNOW = 5, &
       ASH = 6, GUNPOWDER = 7, COAL = 8, WATER = 9, SALTWATER = 10, OIL = 11, ACID = 12, &
       LAVA = 13, NITRO = 14, MERCURY = 15, LN2 = 16, STEAM = 17, SMOKE = 18, METHANE = 19, &
       FIRE = 20, WOOD = 21, PLANT = 22, ICE = 23, METAL = 24, GLASS = 25, C4 = 26, &
       SPARK = 27, BATTERY = 28, CLONE = 29, VOID = 30, TORCH = 31, HEATER = 32, COOLER = 33, &
       SEED = 34, DIRT = 35, MUD = 36, FIREWORK = 37, EMBER = 38, VINE = 39, ROCK = 40
  integer, parameter :: NE = 41
  integer, parameter :: NONE = -1

  ! ---- tools (negative ids share the palette with elements) ---------------
  integer, parameter :: T_ERASE = -1, T_HEAT = -2, T_COOL = -3, T_PUSH = -4, T_PICK = -5
  integer, parameter :: NTOOLS = 5

  ! ---- states of matter ----------------------------------------------------
  integer, parameter :: K_NONE = 0, K_SOLID = 1, K_POWDER = 2, K_LIQUID = 3, K_GAS = 4

  ! ---- palette categories --------------------------------------------------
  integer, parameter :: CAT_POWDER = 1, CAT_LIQUID = 2, CAT_GAS = 3, CAT_SOLID = 4, &
       CAT_SPECIAL = 5, CAT_TOOL = 6

  character(len=12) :: e_name(0:NE-1)
  character(len=96) :: e_desc(0:NE-1)
  integer :: e_kind(0:NE-1), e_cat(0:NE-1), e_color(0:NE-1), e_vary(0:NE-1)
  integer :: e_dens(0:NE-1)          ! air = 10; lighter rises, heavier sinks
  real    :: e_cond(0:NE-1)          ! heat conductivity 0..1
  real    :: e_spawn_t(0:NE-1)       ! temperature of a freshly placed particle (C)
  integer :: e_disp(0:NE-1)          ! how far a liquid spreads sideways per tick
  integer :: e_flam(0:NE-1)          ! chance per 1000 that touching fire ignites it
  real    :: e_ign(0:NE-1)           ! auto-ignition temperature
  integer :: e_burn(0:NE-1)          ! ticks it keeps burning
  integer :: e_burnto(0:NE-1)        ! what is left when it burns out
  real    :: e_burn_t(0:NE-1)        ! temperature while burning
  integer :: e_expl(0:NE-1)          ! explosion radius (0 = not explosive)
  real    :: e_hi_t(0:NE-1)          ! melts / boils above this ...
  integer :: e_hi_to(0:NE-1)         ! ... into this
  real    :: e_lo_t(0:NE-1)          ! freezes / condenses below this ...
  integer :: e_lo_to(0:NE-1)         ! ... into this
  logical :: e_conducts(0:NE-1)      ! carries electricity
  logical :: e_sturdy(0:NE-1)        ! resists acid and explosions
  integer :: e_life(0:NE-1)          ! base lifetime for short-lived particles (0 = forever)
  integer :: e_latent(0:NE-1)        ! latent heat: a phase change happens 1 in N ticks, else the
                                     ! particle soaks up the heat and stays at the threshold

  ! Palette order: what the Elements window lists, top to bottom.
  integer, parameter :: NPAL = NE - 1 + NTOOLS
  integer :: pal(NPAL)

  character(len=12) :: tool_name(NTOOLS)
  character(len=96) :: tool_desc(NTOOLS)
  integer :: tool_color(NTOOLS)

contains

  subroutine def(id, name, cat, kind, color, vary, dens, cond, desc)
    integer, intent(in) :: id, cat, kind, color, vary, dens
    real, intent(in) :: cond
    character(len=*), intent(in) :: name, desc
    e_name(id) = name
    e_cat(id) = cat
    e_kind(id) = kind
    e_color(id) = color
    e_vary(id) = vary
    e_dens(id) = dens
    e_cond(id) = cond
    e_desc(id) = desc
  end subroutine

  subroutine fuel(id, flam, ign, burn, burnto, burn_t)
    integer, intent(in) :: id, flam, burn, burnto
    real, intent(in) :: ign, burn_t
    e_flam(id) = flam
    e_ign(id) = ign
    e_burn(id) = burn
    e_burnto(id) = burnto
    e_burn_t(id) = burn_t
  end subroutine

  subroutine hot(id, t, into)
    integer, intent(in) :: id, into
    real, intent(in) :: t
    e_hi_t(id) = t
    e_hi_to(id) = into
  end subroutine

  subroutine cold(id, t, into)
    integer, intent(in) :: id, into
    real, intent(in) :: t
    e_lo_t(id) = t
    e_lo_to(id) = into
  end subroutine

  subroutine elements_init()
    integer :: i, n, c

    e_spawn_t = 20.0
    e_disp = 0
    e_flam = 0
    e_ign = 1.0e9
    e_burn = 0
    e_burnto = EMPTY
    e_burn_t = 700.0
    e_expl = 0
    e_hi_t = 1.0e9
    e_hi_to = NONE
    e_lo_t = -1.0e9
    e_lo_to = NONE
    e_conducts = .false.
    e_sturdy = .false.
    e_life = 0
    e_latent = 0

    !        id         name          category     state     colour               vary dens cond
    call def(EMPTY,     "Air",        CAT_SPECIAL, K_NONE,   rgb(0, 0, 0),           0,  10, 0.04, &
         "Empty space. Air slowly drifts back to room temperature.")
    call def(WALL,      "Wall",       CAT_SOLID,   K_SOLID,  rgb(128, 128, 128),     4, 999, 0.0, &
         "Indestructible and insulating. Nothing gets through a wall.")
    call def(SAND,      "Sand",       CAT_POWDER,  K_POWDER, rgb(222, 196, 120),    10, 160, 0.15, &
         "Falls and piles up. Melts into glass at 1650 C.")
    call def(STONE,     "Stone",      CAT_POWDER,  K_POWDER, rgb(120, 116, 112),     8, 230, 0.25, &
         "Heavy rubble. Melts back into lava at 1200 C.")
    call def(SALT,      "Salt",       CAT_POWDER,  K_POWDER, rgb(236, 236, 240),     6, 150, 0.2, &
         "Dissolves in water to make salt water.")
    call def(SNOW,      "Snow",       CAT_POWDER,  K_POWDER, rgb(232, 240, 255),     5,  90, 0.2, &
         "Light and cold (-10 C). Melts into water above 1 C.")
    call def(ASH,       "Ash",        CAT_POWDER,  K_POWDER, rgb(90, 88, 86),        8,  60, 0.1, &
         "What is left after a fire. Light enough to float on water.")
    call def(GUNPOWDER, "Gunpowder",  CAT_POWDER,  K_POWDER, rgb(70, 66, 74),        8, 140, 0.1, &
         "Explodes when lit. Chains of it make big blasts.")
    call def(COAL,      "Coal",       CAT_POWDER,  K_POWDER, rgb(34, 32, 32),        6, 150, 0.2, &
         "Hard to light, but burns very hot for a long time.")
    call def(WATER,     "Water",      CAT_LIQUID,  K_LIQUID, rgb(40, 90, 230),       6, 100, 0.5, &
         "Boils at 100 C, freezes at 0 C. Puts out fires.")
    call def(SALTWATER, "Salt Water", CAT_LIQUID,  K_LIQUID, rgb(60, 120, 220),      6, 105, 0.5, &
         "Conducts electricity. Boiling it leaves salt behind.")
    call def(OIL,       "Oil",        CAT_LIQUID,  K_LIQUID, rgb(110, 70, 30),       5,  80, 0.2, &
         "Floats on water and burns, even while it flows.")
    call def(ACID,      "Acid",       CAT_LIQUID,  K_LIQUID, rgb(120, 230, 40),     10, 110, 0.4, &
         "Eats through almost anything except glass and wall.")
    call def(LAVA,      "Lava",       CAT_LIQUID,  K_LIQUID, rgb(255, 90, 10),      20, 200, 0.15, &
         "Molten rock at 1500 C. Cools into stone, sets things alight.")
    call def(NITRO,     "Nitro",      CAT_LIQUID,  K_LIQUID, rgb(200, 220, 120),     5, 120, 0.3, &
         "Nitroglycerin. A liquid that explodes violently when heated.")
    call def(MERCURY,   "Mercury",    CAT_LIQUID,  K_LIQUID, rgb(190, 190, 200),    10, 300, 0.8, &
         "Very heavy liquid metal. Conducts electricity.")
    call def(LN2,       "Liquid N2",  CAT_LIQUID,  K_LIQUID, rgb(200, 230, 255),     6,  80, 0.6, &
         "Liquid nitrogen at -196 C. Freezes whatever it touches.")
    call def(STEAM,     "Steam",      CAT_GAS,     K_GAS,    rgb(180, 190, 210),    10,   5, 0.3, &
         "Hot water vapour. Rises, cools and rains back down.")
    call def(SMOKE,     "Smoke",      CAT_GAS,     K_GAS,    rgb(90, 90, 90),       10,   6, 0.1, &
         "Rises from fires and slowly fades away.")
    call def(METHANE,   "Methane",    CAT_GAS,     K_GAS,    rgb(150, 170, 120),     6,   4, 0.1, &
         "Invisible danger: a light gas that burns in a flash.")
    call def(FIRE,      "Fire",       CAT_GAS,     K_GAS,    rgb(255, 120, 20),     20,   3, 0.5, &
         "Hot, short lived and hungry. Spreads to anything flammable.")
    call def(WOOD,      "Wood",       CAT_SOLID,   K_SOLID,  rgb(140, 90, 40),      10, 999, 0.15, &
         "Solid building block that burns slowly into ash.")
    call def(PLANT,     "Plant",      CAT_SOLID,   K_SOLID,  rgb(40, 180, 50),      20, 999, 0.2, &
         "Drinks water to grow. Very flammable.")
    call def(ICE,       "Ice",        CAT_SOLID,   K_SOLID,  rgb(170, 210, 255),     6, 999, 0.6, &
         "Frozen water at -30 C. Melts above 0 C.")
    call def(METAL,     "Metal",      CAT_SOLID,   K_SOLID,  rgb(110, 120, 140),     4, 999, 0.95, &
         "Conducts heat and electricity. Glows when hot, melts at 1538 C.")
    call def(GLASS,     "Glass",      CAT_SOLID,   K_SOLID,  rgb(170, 220, 230),     3, 999, 0.3, &
         "Clear and acid proof. Made by melting sand.")
    call def(C4,        "C-4",        CAT_SOLID,   K_SOLID,  rgb(230, 220, 180),     4, 999, 0.1, &
         "Plastic explosive. Stable until fire or a spark sets it off.")
    call def(SPARK,     "Spark",      CAT_SPECIAL, K_SOLID,  rgb(255, 255, 140),     0, 999, 0.5, &
         "Electricity. Paint it on metal, salt water or mercury.")
    call def(BATTERY,   "Battery",    CAT_SPECIAL, K_SOLID,  rgb(200, 170, 40),      0, 999, 0.3, &
         "Sends a pulse of electricity into touching conductors.")
    call def(CLONE,     "Clone",      CAT_SPECIAL, K_SOLID,  rgb(200, 200, 40),      0, 999, 0.0, &
         "Copies the first element that touches it, forever.")
    call def(VOID,      "Void",       CAT_SPECIAL, K_SOLID,  rgb(60, 0, 80),         0, 999, 0.0, &
         "Deletes every particle that touches it.")
    call def(TORCH,     "Torch",      CAT_SPECIAL, K_SOLID,  rgb(255, 160, 40),      0, 999, 0.5, &
         "An eternal flame that never goes out.")
    call def(HEATER,    "Heater",     CAT_SPECIAL, K_SOLID,  rgb(220, 60, 40),       0, 999, 0.9, &
         "Holds itself at 800 C and warms its surroundings.")
    call def(COOLER,    "Cooler",     CAT_SPECIAL, K_SOLID,  rgb(60, 120, 220),      0, 999, 0.9, &
         "Holds itself at -150 C and chills its surroundings.")
    call def(SEED,      "Seed",       CAT_POWDER,  K_POWDER, rgb(160, 120, 60),      8, 120, 0.1, &
         "Falls to the ground and grows into a plant when it is watered.")
    call def(DIRT,      "Dirt",       CAT_POWDER,  K_POWDER, rgb(120, 80, 45),      10, 170, 0.2, &
         "Soil. Soaks up water and turns into mud.")
    call def(MUD,       "Mud",        CAT_POWDER,  K_POWDER, rgb(80, 56, 36),        8, 190, 0.3, &
         "Wet dirt. Bakes back into dirt when heated.")
    call def(FIREWORK,  "Firework",   CAT_SPECIAL, K_POWDER, rgb(230, 60, 160),     30, 130, 0.1, &
         "Light it and it shoots upward, then bursts into colourful embers.")
    call def(EMBER,     "Ember",      CAT_SPECIAL, K_GAS,    rgb(255, 200, 80),      0,   2, 0.1, &
         "A glowing spark from a firework. Fades as it falls.")
    call def(VINE,      "Vine",       CAT_SOLID,   K_SOLID,  rgb(30, 140, 60),      20, 999, 0.2, &
         "Creeps slowly across walls and wood on its own.")
    call def(ROCK,      "Rock",       CAT_SOLID,   K_SOLID,  rgb(104, 98, 94),      10, 999, 0.3, &
         "Solid bedrock. Cooling lava hardens into it; melts at 1200 C.")

    ! ---- temperatures of new particles ------------------------------------
    e_spawn_t(SNOW) = -10.0
    e_spawn_t(LAVA) = 1500.0
    e_spawn_t(LN2) = -196.0
    e_spawn_t(STEAM) = 120.0
    e_spawn_t(FIRE) = 800.0
    e_spawn_t(ICE) = -30.0
    e_spawn_t(HEATER) = 800.0
    e_spawn_t(COOLER) = -150.0
    e_spawn_t(TORCH) = 900.0
    e_spawn_t(EMBER) = 600.0
    e_spawn_t(SMOKE) = 80.0

    ! ---- liquids: sideways spread per tick ---------------------------------
    e_disp(WATER) = 5
    e_disp(SALTWATER) = 5
    e_disp(OIL) = 3
    e_disp(ACID) = 4
    e_disp(LAVA) = 1
    e_disp(NITRO) = 3
    e_disp(MERCURY) = 3
    e_disp(LN2) = 6

    ! ---- fuels:  id, chance/1000, ignite C, burn ticks, leaves, burn C -----
    call fuel(WOOD,      40,  280.0, 260, ASH,   750.0)
    call fuel(PLANT,    150,  150.0,  50, ASH,   650.0)
    call fuel(VINE,     150,  150.0,  50, ASH,   650.0)
    call fuel(SEED,     150,  150.0,  20, ASH,   600.0)
    call fuel(OIL,      300,  250.0,  70, SMOKE, 800.0)
    call fuel(COAL,      15,  400.0, 900, ASH,  1100.0)
    call fuel(METHANE, 1000,  200.0,   1, FIRE,  900.0)
    call fuel(GUNPOWDER,1000, 180.0,   1, FIRE,  900.0)
    call fuel(NITRO,   1000,  120.0,   1, FIRE, 1200.0)
    call fuel(C4,       600,  300.0,   1, FIRE, 1500.0)
    call fuel(FIREWORK, 1000, 200.0,  30, EMBER, 600.0)
    e_expl(GUNPOWDER) = 4
    e_expl(NITRO) = 11
    e_expl(C4) = 14

    ! ---- phase changes -----------------------------------------------------
    call hot(SAND, 1650.0, GLASS)
    call hot(STONE, 1200.0, LAVA)
    call hot(SALT, 801.0, LAVA)
    call hot(SNOW, 1.0, WATER)
    call hot(WATER, 100.0, STEAM)
    call cold(WATER, 0.0, ICE)
    call hot(SALTWATER, 102.0, STEAM)
    call cold(SALTWATER, -18.0, ICE)
    call cold(LAVA, 700.0, ROCK)
    call hot(ROCK, 1200.0, LAVA)
    call hot(LN2, -190.0, EMPTY)
    call cold(STEAM, 90.0, WATER)
    call hot(ICE, 0.5, WATER)
    call hot(METAL, 1538.0, LAVA)
    call hot(GLASS, 1700.0, LAVA)
    call hot(MERCURY, 357.0, SMOKE)
    call hot(MUD, 120.0, DIRT)
    call hot(DIRT, 1400.0, LAVA)
    call hot(ASH, 1300.0, LAVA)

    ! ---- electricity, sturdiness, lifetimes ------------------------------
    e_conducts(METAL) = .true.
    e_conducts(SALTWATER) = .true.
    e_conducts(MERCURY) = .true.
    e_sturdy(WALL) = .true.
    e_sturdy(GLASS) = .true.
    e_sturdy(CLONE) = .true.
    e_sturdy(VOID) = .true.
    e_sturdy(BATTERY) = .true.
    e_life(FIRE) = 40
    e_life(SMOKE) = 260
    e_life(SPARK) = 3
    e_life(EMBER) = 60
    e_latent(LN2) = 40
    e_latent(LAVA) = 40
    e_latent(ICE) = 12
    e_latent(SNOW) = 6
    e_latent(WATER) = 4
    e_latent(SALTWATER) = 4

    ! ---- palette order ---------------------------------------------------
    n = 0
    do c = CAT_POWDER, CAT_SPECIAL
      do i = 1, NE - 1
        if (e_cat(i) == c) then
          n = n + 1
          pal(n) = i
        end if
      end do
    end do
    do i = 1, NTOOLS
      n = n + 1
      pal(n) = -i
    end do

    tool_name(1) = "Eraser"
    tool_desc(1) = "Removes particles, walls included. Right-click also erases."
    tool_color(1) = rgb(255, 255, 255)
    tool_name(2) = "Heat"
    tool_desc(2) = "Warms everything under the brush."
    tool_color(2) = rgb(255, 60, 0)
    tool_name(3) = "Cool"
    tool_desc(3) = "Chills everything under the brush."
    tool_color(3) = rgb(0, 160, 255)
    tool_name(4) = "Push"
    tool_desc(4) = "Drag to shove particles around like a hand in the sand."
    tool_color(4) = rgb(255, 0, 255)
    tool_name(5) = "Picker"
    tool_desc(5) = "Click a particle to select its element."
    tool_color(5) = rgb(0, 200, 0)
  end subroutine

  ! Name / colour / description of any palette entry (element or tool).
  subroutine pal_info(id, name, color)
    integer, intent(in) :: id
    character(len=12), intent(out) :: name
    integer, intent(out) :: color
    if (id >= 0) then
      name = e_name(id)
      color = e_color(id)
    else
      name = tool_name(-id)
      color = tool_color(-id)
    end if
  end subroutine

  character(len=12) function kind_name(k)
    integer, intent(in) :: k
    select case (k)
    case (K_SOLID); kind_name = "Solid"
    case (K_POWDER); kind_name = "Powder"
    case (K_LIQUID); kind_name = "Liquid"
    case (K_GAS); kind_name = "Gas"
    case default; kind_name = "-"
    end select
  end function

end module elements
