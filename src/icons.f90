! icons.f90 - 16x16 pixel-art icons and small UI glyphs, one character per pixel (see gfx%art_color).
module icons
  implicit none

  character(len=256), parameter :: IC_APP = &
    "......kkkk......" // &
    "......kLLk......" // &
    "......kLLk......" // &
    "......kLLk......" // &
    ".....kLwLLk....." // &
    "....kLwLLLLk...." // &
    "...kLwLLLLLLk..." // &
    "..kLwLLLLLLLLk.." // &
    "..ksssssssssok.." // &
    ".ksssysssossssk." // &
    ".ksosssssssysok." // &
    "ksssssoyssssssok" // &
    "kssysssssossysok" // &
    "kosssssysssssssk" // &
    ".kkkkkkkkkkkkkk." // &
    "................"

  character(len=256), parameter :: IC_PALETTE = &
    "................" // &
    ".kkkkkkkkkkkkkk." // &
    ".kssskbbbkrrrrk." // &
    ".kssskbbbkrrrrk." // &
    ".kssskbbbkrrrrk." // &
    ".kkkkkkkkkkkkkk." // &
    ".kGGGkoookgggkk." // &
    ".kGGGkoookgggkk." // &
    ".kGGGkoookgggkk." // &
    ".kkkkkkkkkkkkkk." // &
    ".kcccRyyykpppkk." // &
    ".kcccRyyykpppkk." // &
    ".kcccRyyykpppkk." // &
    ".kkkkkkkkkkkkkk." // &
    "................" // &
    "................"

  character(len=256), parameter :: IC_BRUSH = &
    "............kk.." // &
    "...........kggk." // &
    "..........kgggk." // &
    ".........kgggk.." // &
    "........kgggk..." // &
    ".......kgggk...." // &
    "......kBBBk....." // &
    ".....kBBBk......" // &
    "....kkBBk......." // &
    "...krrkk........" // &
    "..krrrrk........" // &
    "..krrrrk........" // &
    ".krrrrk........." // &
    ".krrrk.........." // &
    "kkkk............" // &
    "................"

  character(len=256), parameter :: IC_MONITOR = &
    "kkkkkkkkkkkkkkk." // &
    "kgggggggggggggk." // &
    "kgkkkkkkkkkkkgk." // &
    "kgkdkkkdkkkkkgk." // &
    "kgkkkkkkkkGkkgk." // &
    "kgkdkkkdkGkGkgk." // &
    "kgkkGkkkGkkkkgk." // &
    "kgkGkGkGkkkkkgk." // &
    "kgGkkkGkkkkkkgk." // &
    "kgkkkkkkkkkkkgk." // &
    "kgggggggggggggk." // &
    "kkkkkkkkkkkkkkk." // &
    "......kgk......." // &
    "....kkkkkkk....." // &
    "...kgggggggk...." // &
    "...kkkkkkkkk...."

  character(len=256), parameter :: IC_HELP = &
    "....kkkkkkkk...." // &
    "...kyyyyyyyyk..." // &
    "..kyykkkkkyyyk.." // &
    "..kyykyyyykyyk.." // &
    "..kyyyyyyykyyk.." // &
    "..kyyyyyykyyyk.." // &
    "..kyyyyykyyyyk.." // &
    "..kyyyykyyyyyk.." // &
    "..kyyyykyyyyyk.." // &
    "..kyyyyyyyyyyk.." // &
    "..kyyyykyyyyyk.." // &
    "..kyyyyyyyyyyk.." // &
    "...kyyyyyyyyk..." // &
    "....kkkkkkkk...." // &
    "................" // &
    "................"

  character(len=256), parameter :: IC_INFO = &
    ".....kkkkkk....." // &
    "...kkwwwwwwkk..." // &
    "..kwwwwbbwwwwk.." // &
    ".kwwwwwbbwwwwwk." // &
    ".kwwwwwwwwwwwwk." // &
    "kwwwwwbbbwwwwwwk" // &
    "kwwwwwwbbwwwwwwk" // &
    "kwwwwwwbbwwwwwwk" // &
    "kwwwwwwbbwwwwwwk" // &
    ".kwwwwwbbwwwwwk." // &
    ".kwwwwbbbbwwwwk." // &
    "..kwwwwwwwwwwk.." // &
    "...kkwwwwwwkk..." // &
    ".....kkwwkk....." // &
    ".......kwk......" // &
    "........kk......"

  character(len=256), parameter :: IC_PROPS = &
    "..kkkkkkkkkk...." // &
    "..kwwwwwwwwkk..." // &
    "..kwkkkwwwwkwk.." // &
    "..kwwwwwwwwkkkk." // &
    "..kwkkkkkkwwwwk." // &
    "..kwwwwwwwwwwwk." // &
    "..kwrrwkkkkkwwk." // &
    "..kwrrwwwwwwwwk." // &
    "..kwwwwkkkkkwwk." // &
    "..kwbbwwwwwwwwk." // &
    "..kwbbwkkkkkwwk." // &
    "..kwwwwwwwwwwwk." // &
    "..kwGGwkkkkwwwk." // &
    "..kwwwwwwwwwwwk." // &
    "..kkkkkkkkkkkkk." // &
    "................"

  character(len=256), parameter :: IC_SHUTDOWN = &
    "................" // &
    ".kkkkkkkkkkkkk.." // &
    ".kLLLLLLLLLLLgk." // &
    ".kLkkkkkkkkkLgk." // &
    ".kLknnnnnnnkLgk." // &
    ".kLknnnnnnnkLgk." // &
    ".kLknnnnnnnkLgk." // &
    ".kLknnnnnnnkLgk." // &
    ".kLkkkkkkkkkLgk." // &
    ".kLLLLLLLLLLLgk." // &
    ".kggggggggggggk." // &
    ".kkkkkkkkkkkkkk." // &
    "...kLLLLLLLLk..." // &
    "..kLLLLLLLLLLk.." // &
    "..kkkkkkkkkkkk.." // &
    "................"

  character(len=256), parameter :: IC_LOGO = &
    "................" // &
    "..kkkkkkkkkkk..." // &
    "..kBBBBBBBBBk..." // &
    "...kssssssk....." // &
    "...kssssssk....." // &
    "....kssssk......" // &
    ".....kssk......." // &
    "......kk........" // &
    ".....k..k......." // &
    "....k.s..k......" // &
    "...k..s...k....." // &
    "...k.sss..k....." // &
    "..kBBBBBBBBBk..." // &
    "..kkkkkkkkkkk..." // &
    "................" // &
    "................"

  character(len=256), parameter :: IC_NEW = &
    "................" // &
    "..kkkkkkkk......" // &
    "..kwwwwwwkk....." // &
    "..kwwwwwwkwk...." // &
    "..kwwwwwwkkkk..." // &
    "..kwwwwwwwwwk..." // &
    "..kwwwwwwwwwk..." // &
    "..kwwwwwwwwwk..." // &
    "..kwwwwwwwwwk..." // &
    "..kwwwwwwwwwk..." // &
    "..kwwwwwwwwwk..." // &
    "..kwwwwwwwwwk..." // &
    "..kwwwwwwwwwk..." // &
    "..kkkkkkkkkkk..." // &
    "................" // &
    "................"

  character(len=256), parameter :: IC_OPEN = &
    "................" // &
    "................" // &
    "..........kkk..." // &
    ".........k...k.k" // &
    ".kkk..........kk" // &
    "kyyyk........kkk" // &
    "kyyyykkkkkkk...." // &
    "kyyyyyyyyyyk...." // &
    "kyyykkkkkkkkkkk." // &
    "kyykYYYYYYYYYk.." // &
    "kykYYYYYYYYYk..." // &
    "kkYYYYYYYYYk...." // &
    "kYYYYYYYYYk....." // &
    "kkkkkkkkkkk....." // &
    "................" // &
    "................"

  character(len=256), parameter :: IC_SAVE = &
    "................" // &
    ".kkkkkkkkkkkkk.." // &
    ".kgkwwwwwwwkgk.." // &
    ".kgkwwwwwwwkkk.." // &
    ".kgkwwwwwwwkgk.." // &
    ".kgkwwwwwwwkgk.." // &
    ".kggkkkkkkkggk.." // &
    ".kgggggggggggk.." // &
    ".kggkkkkkkkggk.." // &
    ".kggkLLkkkkggk.." // &
    ".kggkLLkkkkggk.." // &
    ".kggkLLkkkkggk.." // &
    "..kkkkkkkkkkkk.." // &
    "................" // &
    "................" // &
    "................"

  character(len=256), parameter :: IC_PLAY = &
    "................" // &
    "................" // &
    "....kk.........." // &
    "....kGk........." // &
    "....kGGk........" // &
    "....kGGGk......." // &
    "....kGGGGk......" // &
    "....kGGGGGk....." // &
    "....kGGGGk......" // &
    "....kGGGk......." // &
    "....kGGk........" // &
    "....kGk........." // &
    "....kk.........." // &
    "................" // &
    "................" // &
    "................"

  character(len=256), parameter :: IC_PAUSE = &
    "................" // &
    "................" // &
    "...kkkk..kkkk..." // &
    "...knnk..knnk..." // &
    "...knnk..knnk..." // &
    "...knnk..knnk..." // &
    "...knnk..knnk..." // &
    "...knnk..knnk..." // &
    "...knnk..knnk..." // &
    "...knnk..knnk..." // &
    "...knnk..knnk..." // &
    "...kkkk..kkkk..." // &
    "................" // &
    "................" // &
    "................" // &
    "................"

  character(len=256), parameter :: IC_STEP = &
    "................" // &
    "................" // &
    "..kk......kkk..." // &
    "..kbk.....knk..." // &
    "..kbbk....knk..." // &
    "..kbbbk...knk..." // &
    "..kbbbbk..knk..." // &
    "..kbbbbbk.knk..." // &
    "..kbbbbk..knk..." // &
    "..kbbbk...knk..." // &
    "..kbbk....knk..." // &
    "..kbk.....knk..." // &
    "..kk......kkk..." // &
    "................" // &
    "................" // &
    "................"

  character(len=256), parameter :: IC_HEAT = &
    "......kkk......." // &
    ".....kwwwk......" // &
    ".....kwkwk.kk..." // &
    ".....kwkwk......" // &
    ".....kwkwk.kk..." // &
    ".....kwrwk......" // &
    ".....kwrwk.kk..." // &
    ".....kwrwk......" // &
    ".....kwrwk.kk..." // &
    "....kwrrrwk....." // &
    "...kwrrrrrwk...." // &
    "...kwrrrrrwk...." // &
    "...kwrrrrrwk...." // &
    "....kwrrrwk....." // &
    ".....kkkkk......" // &
    "................"

  character(len=256), parameter :: IC_GRAVITY = &
    "................" // &
    "......kkkk......" // &
    "......knnk......" // &
    "......knnk......" // &
    "......knnk......" // &
    "......knnk......" // &
    "......knnk......" // &
    "...kkkknnkkkk..." // &
    "....knnnnnnk...." // &
    ".....knnnnk....." // &
    "......knnk......" // &
    ".......kk......." // &
    "................" // &
    "..kkkkkkkkkkkk.." // &
    "..kggggggggggk.." // &
    "..kkkkkkkkkkkk.."

  character(len=256), parameter :: IC_SCENE = &
    "................" // &
    "kkkkkkkkkkkkkkkk" // &
    "kccccccccccccccc" // &
    "kcccccyycccccccc" // &
    "kccccyyyyccccccc" // &
    "kcccccyycccccccc" // &
    "kccccccccccdcccc" // &
    "kcccccccccdddccc" // &
    "kccccccccdddddcc" // &
    "kcccgccccdddddcc" // &
    "kccgggccccdBdccc" // &
    "kcgggggccccBcccc" // &
    "kGGGGGGGGGGGGGGG" // &
    "kddddddddddddddd" // &
    "kkkkkkkkkkkkkkkk" // &
    "................"

  ! Small glyphs for window buttons, check boxes, menus and the mouse pointer.
  character(len=56), parameter :: GL_CLOSE = &
    "kk....kk" // &
    ".kk..kk." // &
    "..kkkk.." // &
    "...kk..." // &
    "..kkkk.." // &
    ".kk..kk." // &
    "kk....kk"

  character(len=12), parameter :: GL_MIN = &
    "kkkkkk" // &
    "kkkkkk"

  character(len=49), parameter :: GL_CHECK = &
    "......k" // &
    ".....kk" // &
    "k...kkk" // &
    "kk.kkk." // &
    "kkkkk.." // &
    ".kkk..." // &
    "..k...."

  character(len=28), parameter :: GL_DOWN = &
    "kkkkkkk" // &
    ".kkkkk." // &
    "..kkk.." // &
    "...k..."

  character(len=28), parameter :: GL_RIGHT = &
    "k..." // &
    "kk.." // &
    "kkk." // &
    "kkkk" // &
    "kkk." // &
    "kk.." // &
    "k..."

  character(len=209), parameter :: GL_ARROW = &
    "k.........." // &
    "kk........." // &
    "kwk........" // &
    "kwwk......." // &
    "kwwwk......" // &
    "kwwwwk....." // &
    "kwwwwwk...." // &
    "kwwwwwwk..." // &
    "kwwwwwwwk.." // &
    "kwwwwwwwwk." // &
    "kwwwwwwwwwk" // &
    "kwwwwwwkkkk" // &
    "kwwwkwwk..." // &
    "kwwkkwwk..." // &
    "kwk..kwwk.." // &
    "kk...kwwk.." // &
    "k.....kwwk." // &
    "......kwwk." // &
    ".......kk.."

  character(len=144), parameter :: GL_MOVE = &
    ".....kk....." // &
    "....kwwk...." // &
    "...kwwwwk..." // &
    "....kwwk...." // &
    ".kk.kwwk.kk." // &
    "kwwkkwwkkwwk" // &
    "kwwwwwwwwwwk" // &
    ".kk.kwwk.kk." // &
    "....kwwk...." // &
    "...kwwwwk..." // &
    "....kwwk...." // &
    ".....kk....."

end module icons
