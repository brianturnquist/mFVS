!=========================!
!   canada/bc : bcplot_mod
!=========================!
! BC BEC description and fitted plot-model coefficients (former BCPLT1,
! BCPLT2, DGCOEFFS, CRCOEFFS, V2PLOT and V23DUB).
module BCPLOT_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: MRT_ICH, MRT_IDF, MRT_PW, MRT_LW, MRT_FD, MRT_BG, MRT_HW, MRT_CW, MRT_PL, MRT_SE, &
       &MRT_PY, MRT_BA_UB, MRT_DBH_UB, BEC_DESCRIPTION, BCPLOT_SPECIES, MRT_DESCRIPTION, &
       &LTH_DESCRIPTION, STG_DESCRIPTION, BEC, MORT, LTH, STG, TMRT, DGLD1, DGBAL1, DGCR1, &
       &DGDBAL1, DGDBAL2, DGCCF1, DGDSQ1, CRHTDBH, CRHT, CRDBH2, CRBAL, CRLNCCF, CRSD, LV2ATV, &
       &LV2HTCP, LV2HDR, LLTDGOK, LMHTDUB, SEISHT, V2SEICOR, SEICON, XHT1B, XHT2B, GMULT_C, &
       &REIN_C

  !  DEFINITIONS OF VARIABLES IN 'BCPLOT' COMMON BLOCK:

  !     INDEXING CONSTANTS FOR FD & PL MORTALITY MODEL

  ! Variables
  integer :: MRT_ICH,MRT_IDF
  integer :: MRT_PW,MRT_LW,MRT_FD,MRT_BG,MRT_HW
  integer :: MRT_CW,MRT_PL,MRT_SE,MRT_PY
  integer :: MRT_BA_UB,MRT_DBH_UB

  parameter (MRT_ICH = 1, MRT_IDF = 2)
  parameter (MRT_PW = 1, MRT_LW = 2, MRT_FD = 3)
  parameter (MRT_BG = 4, MRT_HW = 5, MRT_CW = 6)
  parameter (MRT_PL = 7, MRT_SE = 8, MRT_PY = 9)
  parameter (MRT_BA_UB = 5, MRT_DBH_UB = 4)

  !     STRUCTURE FOR THE BEC INFORMATION

  TYPE BEC_DESCRIPTION
     SEQUENCE
     character (LEN = 3)  :: Region !KAM  - longest strings
     character (LEN = 4)  :: Zone !ESSF - are shown here
     character (LEN = 3)  :: SubZone !mw2
     character (LEN = 5)  :: Series !01-YC
     character (LEN = 7)  :: FullName !ICHmw2
     character (LEN = 15) :: PrettyName !IDFmw1/01-YC
  end TYPE

  !     STRUCTURE FOR THE FITTED MORTALITY MODELS.

  ! This coefficient bank belongs to the BC model at every default.
  integer, parameter :: BCPLOT_SPECIES = 15

  TYPE MRT_DESCRIPTION
     !  NATIVE COEFFICIENT TABLE (SP05): COMPONENTS HAVE THE VARIANT'S OWN
     !  SPECIES EXTENT, NOT THE SPECIES STORAGE SIZE.
     SEQUENCE
     character (LEN = 15)  :: PrettyName ! BEC to site series
     character (LEN = 1)   :: pad ! stop alignment warning
     logical             :: FIT(BCPLOT_SPECIES) ! TRUE=fitted
     real                :: CON(BCPLOT_SPECIES) ! constant
     real                :: INVDBH(BCPLOT_SPECIES) ! 1./diameter (cm**-1)
     real                :: DBH(BCPLOT_SPECIES) ! diameter (cm)
     real                :: DBHSQ(BCPLOT_SPECIES) ! diameter (cm**2)
     real                :: RDBH(BCPLOT_SPECIES) ! relative diameter (cm/cm)
     real                :: BAL(BCPLOT_SPECIES) ! BAL (m**2/ha)
     real                :: SQRTBA(BCPLOT_SPECIES) ! SQRT((m**2/ha)**0.5)
     real                :: SPH(BCPLOT_SPECIES) ! stems/ha (all trees)
  end TYPE

  !     STRUCTURE FOR THE FITTED LARGE TREE HEIGHT GROWTH MODELS.

  TYPE LTH_DESCRIPTION
     !  NATIVE COEFFICIENT TABLE (SP05): COMPONENTS HAVE THE VARIANT'S OWN
     !  SPECIES EXTENT, NOT THE SPECIES STORAGE SIZE.
     SEQUENCE
     character (LEN = 15)  :: PrettyName ! BEC to site series
     character (LEN = 1)   :: pad ! stop alignment warning
     logical             :: FIT(BCPLOT_SPECIES) ! TRUE=fitted
     real                :: MLT(BCPLOT_SPECIES) ! mult (READCORH keywd)
     real                :: A1(BCPLOT_SPECIES) ! species constant
     real                :: B1(BCPLOT_SPECIES) !
     real                :: B2(BCPLOT_SPECIES) !
     real                :: SI(BCPLOT_SPECIES) ! site constant
     real                :: B3(BCPLOT_SPECIES) !
     real                :: C(BCPLOT_SPECIES) !

     real                :: CN(BCPLOT_SPECIES) ! new structure
     real                :: CNSI(BCPLOT_SPECIES) !
     real                :: DG(BCPLOT_SPECIES) !
     real                :: DG2(BCPLOT_SPECIES) !
     real                :: DBH1(BCPLOT_SPECIES) !
     real                :: DBH2(BCPLOT_SPECIES) !
     real                :: HT2(BCPLOT_SPECIES) !
  end TYPE

  !     STRUCTURE FOR THE SMALL TREE GROWTH MODELS.

  TYPE STG_DESCRIPTION
     !  NATIVE COEFFICIENT TABLE (SP05): COMPONENTS HAVE THE VARIANT'S OWN
     !  SPECIES EXTENT, NOT THE SPECIES STORAGE SIZE.
     SEQUENCE
     character (LEN = 15)  :: PrettyName ! BEC to site series
     character (LEN = 1)   :: pad ! stop alignment warning
     logical             :: FIT(BCPLOT_SPECIES) ! TRUE=fitted
     real                :: CON(BCPLOT_SPECIES) ! spp,SI,site constants
     real                :: LNHT(BCPLOT_SPECIES) ! ln(ht) - ln(m)
     real                :: HT(BCPLOT_SPECIES) ! ht - m
     real                :: CCF(BCPLOT_SPECIES) ! ccf
     real                :: BAL(BCPLOT_SPECIES) ! BA larger trees - m**2ha
     real                :: EXPMLT(BCPLOT_SPECIES) ! Mutliplier  !SBS only
     real                :: HCCFL(BCPLOT_SPECIES) ! HT/CCF      !SBS only
     real                :: CCFSL(BCPLOT_SPECIES) ! CCFS/CCFL   !SBS only
     real                :: SD(BCPLOT_SPECIES) ! standard deviation
  end TYPE

  TYPE (BEC_DESCRIPTION) BEC
  TYPE (MRT_DESCRIPTION) MORT
  TYPE (LTH_DESCRIPTION) LTH
  TYPE (STG_DESCRIPTION) STG

  !     TMRT -- MORTALITY MODEL FOR FD & PL

  real    :: TMRT(MRT_PY,MRT_BA_UB,MRT_DBH_UB)

  !     LARGE TREE DG PARMS (NOT ALREADY IN BASE COMMON BLOCKS)

  !     DGLD1   - LOG DBH COEFFS (NAME MODIFIED FROM NI)
  !     DGBAL1  - BAL COEFFS     (NAME MODIFIED FROM NI)
  !     DGCR1   - CR COEFFS      (NAME MODIFIED FROM NI)
  !     DGDBAL1 - DBH/BAL COEFFS
  !     DGDBAL2 - DBH/BAL COEFFS
  !     DGCCF1  - CCF COEFFS     (NAME MODIFIED FROM NI)
  !     DGDSQ1  - DSQ COEFFS     (NAME MODIFIED FROM NI)

  real    :: DGLD1(MAXSP),DGBAL1(MAXSP),DGCR1(MAXSP)
  real    :: DGDBAL1(MAXSP),DGDBAL2(MAXSP),DGCCF1(MAXSP)
  real    :: DGDSQ1(MAXSP)

  !     ** CROWN PARMS ** (NOT ALREADY IN BASE COMMON BLOCKS)
  !     CRHTDBH - HT/DBH COEFFS
  !     CRHT    - HT COEFFS
  !     CRDBH2  - DBH**2 COEFFS
  !     CRBAL   - BAL COEFFS
  !     CRLNCCF - LN(CCF) COEFFS
  !     CRSD    - STD DEV

  real    :: CRHTDBH(MAXSP),CRHT(MAXSP),CRDBH2(MAXSP),CRBAL(MAXSP)
  real    :: CRLNCCF(MAXSP),CRSD(MAXSP)

  !     VERSION 2 RE-MERGE: COMMON BLOCKS FOR INTERIM CALIBRATION OF MS,PP,ESSF
  !     SOME V2 VARIABLES HAVE PERSISTED IN V3

  !   LV2ATV   - .TRUE. IF VERSION 2 INTERIM CALIBRATION IS ACTIVE (BECSET)
  !   LV2HTCP  - .TRUE. IF FIRST STAND HAS BEEN READ: CONTROLS COPYING OF ARCHIVE
  !              HEIGHT PARAMETERS
  !   LV2HDR   - .TRUE. IF VERSION 2 CALIBRATION INFO HAS BEEN PROCESSED & WRITTEN TO MAIN OUTPUT
  !   XHT1B    - ARCHIVE COPY OF BLKDAT HT1 ARRAY
  !   XHT2B    - ARCHIVE COPY OF BLKDAT HT2 ARRAY
  !   LMHTDUB  - .TRUE. IF METRIC-BASED HT-DUBBING VALUES ARE IN USE (V2 & V3)
  !   LLTDGOK  - .TRUE. IF SPP CAN GROW IN V2; FALSE OTHERWISE
  !   SEICON   - BEC CONSTANTS  (V2)
  !   V2SEICOR - CORRECTION TERMS (V2)
  !   GMULT_C  - MORTALITY MODEL CALCULATE-ONCE (V2)
  !   REIN_C   - MORTALITY MODEL CALCULATE-ONCE (V2)

  logical :: LV2ATV,LV2HTCP,LV2HDR
  logical :: LLTDGOK(MAXSP),LMHTDUB(MAXSP)
  real    :: SEISHT
  real    :: V2SEICOR(MAXSP),SEICON(MAXSP)
  real    :: XHT1B(MAXSP),XHT2B(MAXSP)
  real    :: GMULT_C(2,MAXSP),REIN_C(2,MAXSP)

end module BCPLOT_MOD
