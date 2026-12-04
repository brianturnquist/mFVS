!========================!
!   canada/newmist : dmcom_mod
!========================!
! NISI dwarf mistletoe model state and biocontrol settings.
! The model random-number state stays in COMMON /DMRNCM/ (DMRNCM.f90) for MOD24.
module DMCOM_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: RADIUS, VOLUME, XX, ZZ, FST, LST, CRTHRD, BPCNT, IMMAT, LATENT, SUPRSD, ACTIVE, &
       &DEAD_BC, KNT, INDX, MESH, MXTRAJ, ORIGIN, MXHT, MXTHRX, MXTHRZ, TOP1, DSTLEN, TRAJWT, &
       &SQM2AC, FPM, PIE, HLFPIE, TWOPIE, DMTINY, MAXBC, BIOCONTROL_DESCRIPTION, LDETAIL, NTDN, &
       &DCDN, NEWMOD, ZPDN, DMDMR, DMRATE, SHD1, SHDPTR, DMRDMX, DMOPQM, DMOPAQ, DMOPQ2, &
       &DMLTRX, DMLTNP, DMKTUN, DMETUN, DMSTUN, DMITUN, DMFLWR, DMCAP, DMDETH, DMSURV, DMCLMP, &
       &DMALPH, DMBETA, DMRDFF, SF, NEWSPR, NEWINT, DMINF, DMINF_BC, SHADE, LIGHT, BRKPNT, &
       &PBRKPT, CRAREA, DSTNCE, DMKLDG, BC

  !  **DMCOM  Date of last revision:  12/20/03

  ! Purpose:
  !   Common block variables related to the NISI dwarf mistletoe
  ! routines.

  ! Symbolic names for array indices:

  !     RADIUS  1st element of 3rd index of 'DMRDMX()' array.
  !     VOLUME  2nd element of 3rd index of 'DMRDMX()' array.
  !     XX      1st element of 3rd index of 'CShd()' array.
  !     ZZ      2nd element of 3rd index of 'CShd()' array.
  !     FST     1st element of 3rd index of 'DMSPtr()' [DMTREG]
  !              array.
  !     LST     2nd element of 3rd index of 'DMSPtr()' [DMTREG]
  !              array.
  !     CRTHRD  Number of parts in crown thirds.
  !     BPCNT   Number of breakpoints in crown thirds.

  !     IMMAT     1st element of 3rd index of 'DMINF()' array.
  !     LATENT    2nd element of 3rd index of 'DMINF()' array.
  !     SUPRSD    3rd element of 3rd index of 'DMINF()' array.
  !     ACTIVE    4th element of 3rd index of 'DMINF()' array.
  !     DEAD_BC   5th element of 3rd index of 'DMINF()' array.

  !     KNT     1st element of 2nd index of 'SrcLst()' [DMTREG]
  !              array.
  !     INDX    2nd element of 2nd index of 'SrcLst()' [DMTREG]
  !              array.

  ! Variables
  integer :: RADIUS,VOLUME
  integer :: XX,ZZ
  integer :: FST,LST
  integer :: CRTHRD
  integer :: BPCNT
  integer :: IMMAT,LATENT,SUPRSD,ACTIVE,DEAD_BC
  integer :: KNT,INDX

  parameter(KNT = 1,    INDX = 2)
  parameter(RADIUS = 1, VOLUME = 2)
  parameter(XX = 1,     ZZ = 2)
  parameter(FST = 1,    LST = 2)

  parameter(CRTHRD = 3)
  parameter(BPCNT = CRTHRD + 1)

  !     LIFE HISTORY POOLS

  parameter(IMMAT = 1)
  parameter(LATENT = 2)
  parameter(SUPRSD = 3)
  parameter(ACTIVE = 4)
  parameter(DEAD_BC = 5)

  ! Fixed parameters and common array boundaries:

  !     MESH    The size (MESH) of spatial grid cells.
  !     MXTRAJ  The maximum number of trajectories that will *ever*
  !              arrive at any grid cell. This value must be reviewed
  !              whenever a new trajectory data set is put in DMBLKD.
  !     ORIGIN  The cell (MESH) from which spread field trajectories
  !              emmanate.
  !     MXHT    The maximum height (MESH) of the stand.
  !     MXTHRX  The maximum lateral distance of seed x-travel (MESH)
  !               given a 20 m origin.
  !     MXTHRZ  The maximum vertical distance of seed z-travel (MESH)
  !               given a 20 m origin.
  !     TOP1    The length of the *black box* array Shd1 that
  !              holds all the encoded trajectory information.
  !     DSTLEN  The length of the cumulative binomial-family
  !              distribution.

  ! ORIGIN,...,MXTHRZ must all be evenly divisible by MESH.

  integer :: MESH
  integer :: MXTRAJ
  integer :: ORIGIN
  integer :: MXHT
  integer :: MXTHRX
  integer :: MXTHRZ
  integer :: TOP1
  integer :: DSTLEN

  parameter(MESH = 2)
  parameter(MXTRAJ = 1)
  parameter(MXTHRX = 14/MESH)
  parameter(MXTHRZ = 26/MESH)
  parameter(ORIGIN = 20/MESH)
  parameter(MXHT = 50/MESH)
  parameter(TOP1 = 1496)
  parameter(DSTLEN = 1000)

  ! Some numerical constants.

  !     TRAJWT  The weight of each observation in the shading array;
  !              this is based on the number of paths used in the
  !              trajectory simulation: 1000.
  !     SQM2AC  The conversion factor for acres to square meters.
  !     FPM     The number of feet in one meter.
  !     PIE     The usual meaning of PI (NB: "PI" is a different
  !              variable used elsewhere in the base model.)
  !     HLFPIE  The usual meaning of PI / 2.
  !     TWOPIE  PI * 2.
  !     DMTINY  An arbitrarily small number that is near enough to
  !              zero (in single precision) to mark the stop of some
  !              calculations.

  real    :: TRAJWT
  real    :: SQM2AC
  real    :: FPM
  real    :: PIE
  real    :: HLFPIE
  real    :: TWOPIE
  real    :: DMTINY

  integer :: MAXBC

  parameter(TRAJWT = 1./1000.)
  parameter(SQM2AC = 1./4046.8564)
  parameter(FPM = 3.2808)
  parameter(PIE = 3.14159)
  parameter(HLFPIE = 1.57080)
  parameter(TWOPIE = 6.283185)
  parameter(DMTINY = 1.0E-10)

  parameter(MAXBC = 5) ! max biological control systems

  !     BIOCONTROL PARAMETERS FROM MISBCI KEYWORD

  TYPE BIOCONTROL_DESCRIPTION
     SEQUENCE
     integer :: Spp
     real    :: Mort(ACTIVE)
     real    :: Suprs(ACTIVE)
     real    :: Yr(ACTIVE)
     real    :: HfLf(ACTIVE)
  end TYPE

  ! Common block variables.

  !  >> LOGICAL VARIABLES <<

  !     LOGICAL  LDETAIL    .TRUE. if detailed outputs are requested
  !     LOGICAL  NTDn       .TRUE. after the crownthirds have been
  !                          initialized.
  !     LOGICAL  DCDn       .TRUE. after the inventory damage codes
  !                          have been read.
  !     LOGICAL  NEWMOD     .TRUE. if the NISI model is in effect.
  !     LOGICAL  ZPdn       .TRUE. if the lifehistory pools have been
  !                          initialized.

  !  >> DM RATING <<

  !     INTEGER DMDMR       Default crownthird DM assignments: bottom
  !                          up assignment of DM.
  !                          Index 1: The six DM categories.
  !                          Index 2: Upper (=1), Mid (=2) and Lower
  !                                   (=3) crown third.
  !     INTEGER DMRATE      The NISI DM category assigned to each
  !                          treelist record. The range is from zero
  !                          to six (Hawksworth's DMR).

  !  >> TRAJECTORY INFORMATION <<

  !     INTEGER*2 Shd1      The encoded trajectory information. More
  !                          details on the coding are given in
  !                          DMBSHD.
  !     INTEGER*4 ShdPtr    Matrix of pointers to the 'Shd1()' array.
  !                          There is a pointer for each of the X-
  !                          and Z- positions of the trajectory
  !                          reference frame. Each grid cell is a
  !                          square of length MESH (normally 2
  !                          meters).
  !                          Index 1: Grid cells on the Z- (vertical)
  !                                   axis. Ordering is from the
  !                                   ground (=1) up.
  !                          Index 2: Grid cells on the X-
  !                                   (horizontal) axis. Ordering is
  !                                   from the stem (=1) outward.

  !  >> CROWN GEOMETRY, OPACITY & LIGHT <<

  !     REAL    DMRDMX      Array holding crown geometry information
  !                          for each MESH thickness slice of each
  !                          treelist record.
  !                          Index 1: The treelist record.
  !                          Index 2: The height of the piece of
  !                                   crown, measured in bands of
  !                                   MESH thickness, from the ground
  !                                   (=1) upward.
  !                          Index 3: The estimated radius (=RADIUS)
  !                                   and volume (=VOLUME) of the
  !                                   relevant part of the crown.
  !                                   Units are MESH, normally 2
  !                                   meters.
  !     REAL    DMOPQM      Multiplier that is applied to all the
  !                          species-specific opacity estimates.
  !                          This factor can be used to tie relative
  !                          estimates of opacity to empirical
  !                          measurement.
  !     REAL    DMOPAQ      The relative opacity (PP = LP = 1.0 for
  !                          the NI variant) of each species. Units
  !                          measure the proportion of seeds that
  !                          are *not* intercepted during a 1 meter
  !                          flight path through the canopy of the
  !                          relevant tree species.
  !     REAL    DMOPQ2      Like 'DMOPAQ()', but expressed in MESH
  !                           units.
  !     REAL    DMLtRx      The coefficients for the light-driven
  !                          forward and backward maturation
  !                          effects. Up to four points can be used
  !                          to describe the shape of each response
  !                          surface. The x- (proportion of light)
  !                          and y- (proportion changing state;
  !                          either by going forward from latent to
  !                          flowering, or backward from flowering
  !                          to latent) are {0,1}. Each sequence of
  !                          points must be strictly increasing on
  !                          the x-axis.
  !                          Index 1: The tree species.
  !                          Index 2: Foward (=1) and backward (=2).
  !                          Index 3: X- (=1) and Y- (=2) points.
  !                          Index 4: The number of each point.
  !     INTEGER DMLtnp      The number of points that have been
  !                          chosen to represent the forward and
  !                          backward reactions in 'DMLtRx()'.
  !                          Index 1: The tree species.
  !                          Index 2: The number of points for the
  !                                   forward (=1) and the backward
  !                                   (=2) reactions.

  !  >> LIFE HISTORY <<

  !     INTEGER DMKTUN      A species-specific multiplier that can
  !                          be used to remove treelist records of
  !                          a given DM category from contributing
  !                          to spread.
  !     REAL    DMETUN      A species-specific multiplier that can
  !                          be used to increase or decrease the
  !                          magnitude of spread and intensification
  !                          simultaneously. It works *in addition
  !                          to* the effects of 'DMSTUN()' and
  !                          'DMITUN()'.
  !     REAL    DMSTUN      A species-specific multiplier that can
  !                          be used to increase or decrease the
  !                          magnitude of spread.
  !     REAL    DMITUN      A species-specific multiplier that can
  !                          be used to increase or decrease the
  !                          magnitude of intensification.
  !     INTEGER DMFLWR      The species-specific average time
  !                          (years) between the establishment of a
  !                          successful infection and the earliest
  !                          possible flowering under optimal
  !                          mistletoe conditions.
  !     REAL    DMCAP       The species-specific maximum density of
  !                          infections that are permitted to occupy
  !                          a crown-third. Units are "DM equivalent", which
  !                          means that they are measured the same
  !                          way as DMR: the number of infections
  !                          required per MESH**3, to give an
  !                          observed DMR of 'x'. In other words,
  !                          a way to skirt the issue of how many
  !                          plants it takes to give a DMR.
  !     REAL    DMDETH      The species-specific annual death rate
  !                          of DM infections. The units are:
  !                          'proportion dying per year',
  !                          independent of tree or branch death;
  !                          units are dimensionless {0,1}.
  !     REAL    DMSURV      The species-specific complement of
  !                          'DMDETH()'. Units are dimensionless:
  !                          '1.0 - {0,1}'.

  ! >> SPATIAL EFFECTS <<

  !     REAL    DMCLMP      The amount of clumping found in the
  !                          stand. Units are the variance/mean
  !                          ratio for *all* species combined,
  !                          and may be fixed or dynamic, depending
  !                          on keyword control.
  !     REAL    DMALPH      The DM-dependent autocorrelation term,
  !                          independent of species. Implementation
  !                          details can be found in DMOPTS.
  !     REAL    DMBETA      The distance-dependent autocorrelation
  !                          term, independent of species.
  !                          Implementation details can be found in
  !                          DMOPTS.
  !     INTEGER DMRDFF      Matrix of differences between DM
  !                          categories. This is a simple efficient
  !                          way to record the absolute difference
  !                          between any two DM categories.
  !                          Index 1: The 0:6 DM categories.
  !                          Index 2: The 0:6 DM categories.
  !     REAL    SF          Scaling factor required to adjust
  !                          neighborhood densities of each DM
  !                          category in each sampling ring.
  !                          Implementation details can be found
  !                          in DMAUTO.
  !                          Index 1: The 0:6 DM categories.
  !                          Index 2: The sampling rings.

  !  >> INFECTIONS <<

  !     REAL    NewSpr      The amount of new infection originating
  !                          from spread. Units are "DM equivalents"
  !                          as described above for 'DMCAP()'. This
  !                          is required in a common block only so
  !                          that it can be printed in the detailed
  !                          output file.
  !                          Index 1: The treelist record.
  !                          Index 2: The crown third.
  !     REAL    NewInt      The amount of new infection originating
  !                          from intensification. Units are "DM
  !                          equivalents"as described above for
  !                          'DMCAP()'. This is required in a common
  !                          block only so that it can be printed in
  !                          the detailed output file.
  !                          Index 1: The treelist record.
  !                          Index 2: The crown third.
  !     REAL    DMINF       The infection density (DMR/MESH**3) of
  !                          each life history stage, in each crown
  !                          third of each treelist record's canopy.
  !                          Index 1: The treelist record.
  !                          Index 2: The crown third.
  !                          Index 3: The life history class:
  !                                   immature (=IMMAT), latent
  !                                   (=LATENT), suppressed
  !                                   (=QACTV) and flowering
  !                                   (=ACTIVE). plus the biocontrol
  !                                   equivalents.

  !  >> MORE CROWN GEOMETRY, OPACITY & LIGHT <<

  !     REAL    Shade       Opacity per layer
  !     REAL    Light       Heightwise light extinction array; {0,1}
  !                          where 0 means no light and 1 means full
  !                          sky illumination.
  !     REAL    BrkPnt      The four breakpoints that divide each
  !                          tree's canopy into three equal pieces:
  !                          crown thirds. Units are MESH (normally
  !                          2 meters), and apply to the current
  !                          time step.
  !     REAL    PBrkPt      The four breakpoints that divide each
  !                          tree's canopy into three equal pieces:
  !                          crown thirds. Units are MESH (normally
  !                          2 meters), and apply to the previous
  !                          time step.
  !     REAL    CrArea      The area (acres) of each sampling
  !                          *disc*. This value is used to predicted
  !                          the mean number of trees expected in a
  !                          sampling disc, and is subsequently
  !                          modified to estimate a sampling *ring*.
  !     REAL    Dstnce      The distance (meters) between the center
  !                          (target tree) and the mid-point of each
  !                          sampling ring.

  !  >> KLUDGE <<

  !  Temporary (93 Oct 4) variable for MISGET and MISPUT

  !     REAL    DMKLDG      A quick fix to allow a number of
  !                          variables to be passed quickly to the
  !                          MISGET and MISPUT routines: each
  !                          treelist records breakpoints, previous
  !                          breakpoints, and the infection levels
  !                          of each life history stage in each
  !                          crown third of the canopy.

  !  >> RANDOM NUMBERS <<

  !     DOUBLE  DMS0        Random number modulus 0
  !     DOUBLE  DMS1        Random number modulus 1
  !     REAL    DMSS        Starting seed.

  logical :: LDETAIL
  logical :: NTDn
  logical :: DCDn
  logical :: NEWMOD
  logical :: ZPdn

  integer :: DMDMR(0:6,CRTHRD)
  integer :: DMRATE(MAXTRE)
  integer :: Shd1(TOP1) !
  integer :: ShdPtr(MXTHRZ,MXTHRX) !

  real    :: DMRDMX(MAXTRE,MXHT,VOLUME)
  real    :: DMOPQM
  real    :: DMOPAQ(MAXSP)
  real    :: DMOPQ2(MAXSP)

  real    :: DMLtRx(MAXSP,2,2,4)
  integer :: DMLtnp(MAXSP,2)

  integer :: DMKTUN(MAXSP)
  real    :: DMETUN(MAXSP)
  real    :: DMSTUN(MAXSP)
  real    :: DMITUN(MAXSP)

  integer :: DMFLWR(MAXSP)
  real    :: DMCAP(MAXSP)
  real    :: DMDETH(MAXSP)
  real    :: DMSURV(MAXSP)

  real    :: DMCLMP
  real    :: DMALPH
  real    :: DMBETA
  integer :: DMRDFF(0:6,0:6)
  real    :: SF(0:6,MXTHRX)

  real    :: NewSpr(MAXTRE,CRTHRD)
  real    :: NewInt(MAXTRE,CRTHRD)
  real    :: DMINF(MAXTRE,CRTHRD,DEAD_BC)
  real    :: DMINF_BC(MAXTRE,CRTHRD,ACTIVE,MAXBC)
  real    :: Shade(MXHT),Light(MXHT)
  real    :: BrkPnt(MAXTRE,BPCNT)
  real    :: PBrkPt(MAXTRE,BPCNT)
  real    :: CrArea(MXTHRX)
  real    :: Dstnce(MXTHRX)

  real    :: DMKLDG(2*BPCNT + CRTHRD*DEAD_BC + CRTHRD*ACTIVE*MAXBC)

  ! Common block for random number generator.

  ! Common block for biocontrol parameters

  TYPE (BIOCONTROL_DESCRIPTION) BC(MAXBC)

  ! End segment.

  ! Load-time values formerly in BLOCK DATA DMBLKD.
  integer :: I
  data ( Shd1(i), i = 1,  120 ) /&
       &1,    98,     1,    18,     1,    10,     1,     9,&
       &1,     8,     1,     7,     1,     6,     1,     5,&
       &1,     4,     1,     3,     1,     2,     1,   100,&
       &1,    16,     1,    10,     1,     9,     1,     8,&
       &1,     7,     1,     6,     1,     5,     1,     4,&
       &1,     3,     1,   104,     1,    14,     1,    10,&
       &1,     9,     1,     8,     1,     7,     1,     6,&
       &1,     5,     1,     4,     1,   110,     1,    12,&
       &1,    10,     1,     9,     1,     8,     1,     7,&
       &1,     6,     1,     5,     1,   119,     1,    10,&
       &1,    10,     1,     9,     1,     8,     1,     7,&
       &1,     6,     1,   137,     1,     8,     1,    10,&
       &1,     9,     1,     8,     1,     7,     1,   167,&
       &1,     6,     1,    10,     1,     9,     1,     8,&
       &1,   232,     1,     4,     1,    10,     1,     9 /

  data ( Shd1(i), i = 121,  240 ) /&
       &1,   397,     1,     2,     1,    10,     1,    38,&
       &1,    12,     1,    10,     1,    11,     1,    12,&
       &1,    13,     1,    12,     1,    11,     1,   384,&
       &1,     2,     1,    10,     1,   222,     1,     4,&
       &1,    10,     1,    11,     1,   107,     1,     6,&
       &1,    10,     1,    11,     1,    12,     1,   103,&
       &1,    32,     1,    10,     1,    11,     1,    12,&
       &1,    13,     2,    13,     2,    12,     2,    11,&
       &2,    10,     2,     9,     2,     8,     2,     7,&
       &2,     6,     2,     5,     2,     4,     2,     3,&
       &2,     2,     1,   105,     1,    18,     1,    10,&
       &1,     9,     1,     8,     1,     7,     2,     7,&
       &2,     6,     2,     5,     2,     4,     2,     3,&
       &1,   111,     1,    16,     1,    10,     1,     9,&
       &1,     8,     1,     7,     2,     7,     2,     6 /

  data ( Shd1(i), i = 241,  360 ) /&
       &2,     5,     2,     4,     1,   118,     1,    14,&
       &1,    10,     1,     9,     1,     8,     1,     7,&
       &2,     7,     2,     6,     2,     5,     1,   129,&
       &1,    12,     1,    10,     1,     9,     1,     8,&
       &2,     8,     2,     7,     2,     6,     1,   148,&
       &1,    10,     1,    10,     1,     9,     1,     8,&
       &2,     8,     2,     7,     1,   176,     1,     8,&
       &1,    10,     1,     9,     1,     8,     2,     8,&
       &1,   224,     1,     6,     1,    10,     1,     9,&
       &2,     9,     1,   286,     1,     4,     1,    10,&
       &1,     9,     1,   338,     1,     2,     1,    10,&
       &1,   272,     1,     4,     1,    10,     1,    11,&
       &1,   221,     1,     6,     1,    10,     1,    11,&
       &2,    11,     1,   135,     1,     8,     1,    10,&
       &1,    11,     1,    12,     2,    12,     1,   111 /

  data ( Shd1(i), i = 361,  480 ) /&
       &1,    22,     1,    10,     1,     9,     1,     8,&
       &2,     8,     2,     7,     2,     6,     3,     6,&
       &3,     5,     3,     4,     3,     3,     3,     2,&
       &1,   115,     1,    20,     1,    10,     1,     9,&
       &1,     8,     2,     8,     2,     7,     2,     6,&
       &3,     6,     3,     5,     3,     4,     3,     3,&
       &1,   121,     1,    18,     1,    10,     1,     9,&
       &1,     8,     2,     8,     2,     7,     2,     6,&
       &3,     6,     3,     5,     3,     4,     1,   126,&
       &1,    16,     1,    10,     1,     9,     1,     8,&
       &2,     8,     2,     7,     2,     6,     3,     6,&
       &3,     5,     1,   137,     1,    14,     1,    10,&
       &1,     9,     2,     9,     2,     8,     2,     7,&
       &3,     7,     3,     6,     1,   152,     1,    12,&
       &1,    10,     1,     9,     2,     9,     2,     8 /

  data ( Shd1(i), i = 481,  600 ) /&
       &2,     7,     3,     7,     1,   173,     1,    10,&
       &1,    10,     1,     9,     2,     9,     2,     8,&
       &3,     8,     1,   199,     1,     8,     1,    10,&
       &1,     9,     2,     9,     2,     8,     1,   218,&
       &1,     6,     1,    10,     2,    10,     2,     9,&
       &1,   213,     1,     4,     1,    10,     2,    10,&
       &1,   200,     1,     6,     1,    10,     1,    11,&
       &2,    11,     1,   234,     1,     8,     1,    10,&
       &1,    11,     2,    11,     2,    12,     1,    99,&
       &1,    10,     1,    10,     1,    11,     1,    12,&
       &2,    12,     2,    13,     1,   126,     1,    24,&
       &1,    10,     1,     9,     2,     9,     2,     8,&
       &3,     8,     3,     7,     3,     6,     4,     6,&
       &4,     5,     4,     4,     4,     3,     4,     2,&
       &1,   130,     1,    22,     1,    10,     1,     9 /

  data ( Shd1(i), i = 601,  720 ) /&
       &2,     9,     2,     8,     3,     8,     3,     7,&
       &3,     6,     4,     6,     4,     5,     4,     4,&
       &4,     3,     1,   134,     1,    20,     1,    10,&
       &1,     9,     2,     9,     2,     8,     3,     8,&
       &3,     7,     3,     6,     4,     6,     4,     5,&
       &4,     4,     1,   140,     1,    18,     1,    10,&
       &1,     9,     2,     9,     2,     8,     3,     8,&
       &3,     7,     3,     6,     4,     6,     4,     5,&
       &1,   151,     1,    16,     1,    10,     1,     9,&
       &2,     9,     2,     8,     3,     8,     3,     7,&
       &4,     7,     4,     6,     1,   162,     1,    14,&
       &1,    10,     1,     9,     2,     9,     2,     8,&
       &3,     8,     3,     7,     4,     7,     1,   178,&
       &1,    12,     1,    10,     1,     9,     2,     9,&
       &2,     8,     3,     8,     3,     7,     1,   192 /

  data ( Shd1(i), i = 721,  840 ) /&
       &1,    10,     1,    10,     2,    10,     2,     9,&
       &3,     9,     4,     9,     1,   205,     1,     8,&
       &1,    10,     2,    10,     2,     9,     3,     9,&
       &1,   211,     1,     6,     1,    10,     2,    10,&
       &3,    10,     1,   276,     1,    12,     1,    10,&
       &1,    11,     2,    11,     2,    12,     3,    12,&
       &4,    12,     1,   160,     1,    10,     1,    10,&
       &1,    11,     2,    11,     2,    12,     3,    12,&
       &1,   152,     1,    34,     1,    10,     1,    11,&
       &2,    11,     2,    12,     3,    12,     4,    12,&
       &4,    11,     5,    11,     5,    10,     5,     9,&
       &5,     8,     5,     7,     5,     6,     5,     5,&
       &5,     4,     5,     3,     5,     2,     1,   156,&
       &1,    24,     1,    10,     1,     9,     2,     9,&
       &3,     9,     3,     8,     4,     8,     4,     7 /

  data ( Shd1(i), i = 841,  960 ) /&
       &4,     6,     5,     6,     5,     5,     5,     4,&
       &5,     3,     1,   161,     1,    30,     1,    10,&
       &1,    11,     2,    11,     2,    12,     3,    12,&
       &4,    12,     4,    11,     5,    11,     5,    10,&
       &5,     9,     5,     8,     5,     7,     5,     6,&
       &5,     5,     5,     4,     1,   168,     1,    28,&
       &1,    10,     1,    11,     2,    11,     2,    12,&
       &3,    12,     4,    12,     4,    11,     5,    11,&
       &5,    10,     5,     9,     5,     8,     5,     7,&
       &5,     6,     5,     5,     1,   178,     1,    26,&
       &1,    10,     1,    11,     2,    11,     2,    12,&
       &3,    12,     4,    12,     4,    11,     5,    11,&
       &5,    10,     5,     9,     5,     8,     5,     7,&
       &5,     6,     1,   189,     1,    16,     1,    10,&
       &2,    10,     2,     9,     3,     9,     4,     9 /

  data ( Shd1(i), i = 961, 1080 ) /&
       &4,     8,     5,     8,     5,     7,     1,   207,&
       &1,    22,     1,    10,     1,    11,     2,    11,&
       &2,    12,     3,    12,     4,    12,     4,    11,&
       &5,    11,     5,    10,     5,     9,     5,     8,&
       &1,   230,     1,    20,     1,    10,     1,    11,&
       &2,    11,     2,    12,     3,    12,     4,    12,&
       &4,    11,     5,    11,     5,    10,     5,     9,&
       &1,   287,     1,    18,     1,    10,     1,    11,&
       &2,    11,     2,    12,     3,    12,     4,    12,&
       &4,    11,     5,    11,     5,    10,     1,   283,&
       &1,    16,     1,    10,     1,    11,     2,    11,&
       &2,    12,     3,    12,     4,    12,     4,    11,&
       &5,    11,     1,   179,     1,    14,     1,    10,&
       &1,    11,     2,    11,     2,    12,     3,    12,&
       &4,    12,     4,    11,     1,   232,     1,    28 /

  data ( Shd1(i), i = 1081, 1200 ) /&
       &1,    10,     2,    10,     2,     9,     3,     9,&
       &4,     9,     4,     8,     5,     8,     5,     7,&
       &5,     6,     6,     6,     6,     5,     6,     4,&
       &6,     3,     6,     2,     1,   240,     1,    30,&
       &1,    10,     1,    11,     2,    11,     3,    11,&
       &4,    11,     5,    11,     5,    10,     6,    10,&
       &6,     9,     6,     8,     6,     7,     6,     6,&
       &6,     5,     6,     4,     6,     3,     1,   253,&
       &1,    28,     1,    10,     1,    11,     2,    11,&
       &3,    11,     4,    11,     5,    11,     5,    10,&
       &6,    10,     6,     9,     6,     8,     6,     7,&
       &6,     6,     6,     5,     6,     4,     1,   275,&
       &1,    26,     1,    10,     1,    11,     2,    11,&
       &3,    11,     4,    11,     5,    11,     5,    10,&
       &6,    10,     6,     9,     6,     8,     6,     7 /

  data ( Shd1(i), i = 1201, 1320 ) /&
       &6,     6,     6,     5,     1,   329,     1,    20,&
       &1,    10,     2,    10,     3,    10,     4,    10,&
       &4,     9,     5,     9,     5,     8,     6,     8,&
       &6,     7,     6,     6,     1,   358,     1,    18,&
       &1,    10,     2,    10,     3,    10,     4,    10,&
       &5,    10,     5,     9,     6,     9,     6,     8,&
       &6,     7,     1,   323,     1,    16,     1,    10,&
       &2,    10,     3,    10,     4,    10,     5,    10,&
       &5,     9,     6,     9,     6,     8,     1,   272,&
       &1,    14,     1,    10,     2,    10,     3,    10,&
       &4,    10,     5,    10,     5,     9,     6,     9,&
       &1,   201,     1,    12,     1,    10,     2,    10,&
       &3,    10,     4,    10,     5,    10,     5,     9,&
       &1,    78,     1,    14,     1,    10,     1,    11,&
       &2,    11,     3,    11,     4,    11,     5,    11 /

  data ( Shd1(i), i = 1321, 1440 ) /&
       &5,    10,     1,   209,     1,    30,     1,    10,&
       &2,    10,     3,    10,     4,    10,     5,    10,&
       &5,     9,     6,     9,     6,     8,     6,     7,&
       &6,     6,     6,     5,     7,     5,     7,     4,&
       &7,     3,     7,     2,     1,   199,     1,    28,&
       &1,    10,     2,    10,     3,    10,     4,    10,&
       &5,    10,     5,     9,     6,     9,     6,     8,&
       &6,     7,     6,     6,     6,     5,     7,     5,&
       &7,     4,     7,     3,     1,   184,     1,    26,&
       &1,    10,     2,    10,     3,    10,     4,    10,&
       &5,    10,     5,     9,     6,     9,     6,     8,&
       &6,     7,     6,     6,     6,     5,     7,     5,&
       &7,     4,     1,   162,     1,    24,     1,    10,&
       &2,    10,     3,    10,     4,    10,     5,    10,&
       &5,     9,     6,     9,     6,     8,     6,     7 /

  data ( Shd1(i), i = 1441, 1496 ) /&
       &6,     6,     6,     5,     7,     5,     1,   127,&
       &1,    22,     1,    10,     2,    10,     3,    10,&
       &4,    10,     5,    10,     5,     9,     6,     9,&
       &6,     8,     6,     7,     6,     6,     6,     5,&
       &1,    54,     1,    20,     1,    10,     2,    10,&
       &3,    10,     4,    10,     5,    10,     5,     9,&
       &6,     9,     6,     8,     6,     7,     6,     6 /

  data ShdPtr  /&
       &1,    23,    43,    61,    77,    91,   103,   113,&
       &121,   127,   143,   149,   157,   167,   203,   225,&
       &245,   263,   279,   293,   305,   315,   323,   329,&
       &337,   347,   359,   385,   409,   431,   451,   469,&
       &485,   499,   511,   521,   529,   539,   551,   565,&
       &593,   619,   643,   665,   685,   703,   719,   733,&
       &745,   755,   771,     0,   785,   823,   851,   885,&
       &917,   947,   967,   993,  1017,  1039,  1059,     0,&
       &0,  1077,  1109,  1143,  1175,  1205,  1229,  1251,&
       &1271,  1289,  1305,     0,     0,     0,  1323,  1357,&
       &1389,  1419,  1447,  1473,     0,     0,     0,     0,&
       &0,     0,     0 /
end module DMCOM_MOD
