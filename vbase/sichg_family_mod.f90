!========================================================!
!   Find the age for each species' site index estimate   !
!========================================================!
! Site curves refer to total age or to age at breast height. The variants differ
! in coefficients, and in the species whose site curve is in meters. CA and NC
! have separate SICHG routines.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: 5d725206 (MRG04e).
!   SICHG_BM  bm/sichg.f  BM
!   SICHG_EC  ec/sichg.f  EC
!   SICHG_PN  pn/sichg.f  OP, PN
!   SICHG_SO  so/sichg.f  SO
!   SICHG_WC  wc/sichg.f  WC
!   SICHG_WS  ws/sichg.f  WS
module SICHG_SHARED_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_BM, MAXSP_EC, MAXSP_PN, MAXSP_SO, MAXSP_WC, MAXSP_WS
  implicit none
  private
  public :: SICHG_SHARED

  ! A AND B ARE COEFFICIENTS FOR A LINEAR RELATION OF AGE TO BREAST HEIGHT AS A
  ! FUNCTION OF SITE INDEX. THE LINEAR RELATION IS AN ESTIMATE FROM THE LOWER END
  ! POINT OF A HEIGHT GROWTH CURVE TO THE ORIGIN (0 AGE; 0 TOT TREE HT.)
  ! THESE COEFFICIENTS SHOULD BE COMPATIBLE WITH SIMILAR VALUES USED IN THE
  ! ESSUBH AND SMHTGF SUBROUTINES.
  ! REFLOC IS 'T' FOR A CURVE BY TOTAL AGE, 'B' BY AGE AT BREAST HEIGHT.

  ! BM
  !  1=WP  2=WL  3=DF  4=GF  5=MH  6=WJ  7=LP  8=ES  9=AF 10=PP 11=WB 12=LM
  ! 13=PY 14=YC 15=AS 16=CW 17=OS 18=OH
  real    :: A_BM(MAXSP_BM),B_BM(MAXSP_BM)
  character(len=1) :: REFLOC_BM(MAXSP_BM)
  integer :: REFAGE_BM(MAXSP_BM)
  data A_BM/&
       &18.43316,  8.11668,   8.50000,  9.01840, 45.24969,&
       &34.0000, 10.65724,  33.72545, 13.88200,  8.00000,&
       &34.0000,  34.0000,  11.56252, 11.56252,  34.0000,&
       &11.56252,   8.0000,  11.56252/
  data B_BM/&
       &-0.13399, -0.05661,  -0.05000, -0.05700, -1.28885,&
       &-0.20000, -0.10667, -0.274509, -0.06588, -0.04286,&
       &-0.20000, -0.20000,  -0.05586, -0.05586, -0.20000,&
       &-0.05586, -0.04286,  -0.05586/
  data REFLOC_BM/&
       &'T',      'B',       'B',      'B',      'B',&
       &'T',      'T',       'B',      'B',      'B',&
       &'T',      'T',       'B',      'B',      'B',&
       &'B',      'B',       'B'/
  data REFAGE_BM/&
       &50,       50,        50,       50,      100,&
       &100,       50,       100,      100,      100,&
       &100,      100,       100,      100,       80,&
       &100,      100,       100/

  ! EC
  !  1=WP  2=WL  3=DF  4=SF  5=RC  6=GF  7=LP  8=ES  9=AF 10=PP 11=WH 12=MH
  ! 13=PY 14=WB 15=NF 16=WF 17=LL 18=YC 19=WJ 20=BM 21=VN 22=RA 23=PB 24=GC
  ! 25=DG 26=AS 27=CW 28=WO 29=PL 30=WI 31=OS 32=OH
  real    :: A_EC(MAXSP_EC),B_EC(MAXSP_EC)
  character(len=1) :: REFLOC_EC(MAXSP_EC)
  integer :: REFAGE_EC(MAXSP_EC)
  data A_EC/&
       &18.43316,  8.11680,  8.50000,  9.01840, 24.62857,&
       &9.01840,  7.78447, 33.72545, 13.88200,  8.00000,&
       &6.15767, 45.24969, 11.56252, 11.56252, 7.938059,&
       &9.01840,  8.11668, 11.56252, 11.56252, 11.56252,&
       &11.56252,  3.28241, 11.56252, 11.56252, 11.56252,&
       &11.56252, 11.56252,  4.94166, 11.56252, 11.56252,&
       &45.24960, 11.56252/
  data B_EC/&
       &-0.13399, -0.05661, -0.05000, -0.05700, -0.20465,&
       &-0.05700, -0.05013,-0.274509, -0.06590, -0.04286,&
       &-0.03596, -1.28885, -0.05586, -0.05586, -0.02873,&
       &-0.05700, -0.05661, -0.05586, -0.05586, -0.05586,&
       &-0.05586, -0.02987, -0.05586, -0.05586, -0.05586,&
       &-0.05586, -0.05586, -0.02419, -0.05586, -0.05586,&
       &-1.28885, -0.05586/
  data REFLOC_EC/&
       &'T', 'B', 'B', 'B', 'T', 'B', 'T', 'B', 'B', 'B',&
       &'B', 'B', 'B', 'B', 'B', 'B', 'B', 'B', 'B', 'B',&
       &'B', 'T', 'B', 'B', 'B', 'B', 'B', 'B', 'B', 'B',&
       &'B', 'B'/
  data REFAGE_EC/&
       &50,  50,  50,  50, 100,  50, 100, 100, 100, 100,&
       &50, 100, 100, 100, 100,  50,  50, 100, 100, 100,&
       &100,  20, 100, 100, 100, 100, 100,  50, 100, 100,&
       &100, 100/

  ! PN
  !  1=SF  2=WF  3=GF  4=AF  5=RF  6=    7=NF  8=YC  9=IC 10=ES 11=LP 12=JP
  ! 13=SP 14=WP 15=PP 16=DF 17=RW 18=RC 19=WH 20=MH 21=BM 22=RA 23=WA 24=PB
  ! 25=GC 26=AS 27=CW 28=WO 29=J  30=LL 31=WB 32=KP 33=PY 34=DG 35=HT 36=CH
  ! 37=WI 38=   39=OT. WC has the same species.
  real    :: A_PN(MAXSP_PN),B_PN(MAXSP_PN)
  character(len=1) :: REFLOC_PN(MAXSP_PN)
  integer :: REFAGE_PN(MAXSP_PN)
  data A_PN/&
       &21.35000, 9.01840,   9.01840, 33.72545, 14.81367,&
       &6.01954, 7.938059, 11.56252,  8.00000, 33.72545,&
       &10.65724, 8.000000, 21.02281, 21.02281,  8.00000,&
       &4.94166, 11.56252,  6.01954,  6.15767, 45.24969,&
       &11.56252,  3.28241, 5*11.56252,4.94166, 11.56252,&
       &8.11668,9*11.56252/
  data B_PN/&
       &-0.10290, -0.05700, -0.05700, -0.27451, -0.11174,&
       &-0.03636, -0.02873, -0.05586, -0.04286, -0.27451,&
       &-0.10667, -0.04259, -0.15978, -0.15978, -0.04286,&
       &-0.02419, -0.05586, -0.03636, -0.03596, -1.28885,&
       &-0.05586, -0.02987,  5*-0.05586,-0.02419,-0.05586,&
       &-0.05661,9*-0.05586/
  data REFLOC_PN/&
       &10*'B','T',10*'B','T',17*'B'/
  data REFAGE_PN/&
       &100,50,50,100,50,50,4*100,50,4*100,50,100,2*50,2*100,&
       &20,5*100,50,100,50,9*100/

  ! SO
  !  1=WP  2=SP  3=DF  4=WF  5=MH  6=IC  7=LP  8=ES  9=SH 10=PP 11=JU 12=GF
  ! 13=AF 14=SF 15=NF 16=WB 17=WL 18=RC 19=WH 20=PY 21=WA 22=RA 23=BM 24=AS
  ! 25=CW 26=CH 27=WO 28=WI 29=GC 30=MC 31=MB 32=OS 33=OH
  real    :: A_SO(MAXSP_SO),B_SO(MAXSP_SO)
  character(len=1) :: REFLOC_SO(MAXSP_SO)
  integer :: REFAGE_SO(MAXSP_SO)
  data A_SO/&
       &18.43316,  8.00000,  8.50000,  9.01840, 45.24969,&
       &9.01840, 10.65724, 33.72545,  0.00000,  8.00000,&
       &34.0000,  9.01840, 13.88200,  9.01840, 7.938059,&
       &34.0000,  8.11680, 24.62857,  6.15767, 11.56252,&
       &11.56252,  3.28241, 11.56252,  34.0000, 11.56252,&
       &11.56252,  00.0000, 11.56252, 11.56252, 11.56252,&
       &11.56252,  8.50000, 11.56252/
  data B_SO/&
       &-0.13399, -0.04286, -0.05000, -0.05700, -1.28885,&
       &-0.05700, -0.10667,-0.274509, -0.00000, -0.04286,&
       &-0.20000, -0.05700, -0.06588, -0.05700, -0.02873,&
       &-0.20000, -0.05661, -0.20465, -0.03596, -0.05586,&
       &-0.05586, -0.02987, -0.05586, -0.20000, -0.05586,&
       &-0.05586, -0.00000, -0.05586, -0.05586, -0.05586,&
       &-0.05586, -0.05000, -0.05586/
  data REFLOC_SO/&
       &'T', 'B', 'B', 'B', 'B', 'B', 'T', 'B', 'B', 'B',&
       &'T', 'B', 'B', 'B', 'B', 'T', 'B', 'T', 'B', 'B',&
       &'B', 'T', 'B', 'B', 'B', 'B', 'B', 'B', 'B', 'B',&
       &'B', 'B', 'B'/
  data REFAGE_SO/&
       &50, 100,  50,  50, 100,  50,  50, 100,  50, 100,&
       &100,  50, 100,  50, 100, 100,  50, 100,  50, 100,&
       &100,  20, 100,  80, 100, 100,  50, 100, 100, 100,&
       &100,  50, 100/

  ! WC
  real    :: A_WC(MAXSP_WC),B_WC(MAXSP_WC)
  character(len=1) :: REFLOC_WC(MAXSP_WC)
  integer :: REFAGE_WC(MAXSP_WC)
  data A_WC/&
       &21.35000, 9.01840,   9.01840, 33.72545, 14.81367,&
       &14.81367, 7.938059, 11.56252,  8.00000, 33.72545,&
       &10.65724, 8.000000, 21.02281, 21.02281,  8.00000,&
       &11.56252, 11.56252, 11.56252,  6.15767, 45.24969,&
       &11.56252,  3.28241, 5*11.56252, 4.94166,11.56252,&
       &8.11668,9*11.56252/
  data B_WC/&
       &-0.10290, -0.05700, -0.05700, -0.27451, -0.11174,&
       &-0.11174, -0.02873, -0.05586, -0.04286, -0.27451,&
       &-0.10667, -0.04259, -0.15978, -0.15978, -0.04286,&
       &-0.05586, -0.05586, -0.05586, -0.03596, -1.28885,&
       &-0.05586, -0.02987, 5*-0.05586,-0.02419, -0.05586,&
       &-0.05661,9*-0.05586/
  data REFLOC_WC/&
       &10*'B','T',10*'B','T',17*'B'/
  data REFAGE_WC/&
       &100,50,50,100,50,50,4*100,50,7*100,50,100,100,20,5*100,50,&
       &100,50,9*100/

  ! WS
  !  1=SP  2=DF  3=WF  4=GS  5=IC  6=JP  7=RF  8=PP  9=LP 10=WB 11=WP 12=PM
  ! 13=SF 14=KP 15=FP 16=CP 17=LM 18=MP 19=GP 20=WE 21=GB 22=BD 23=RW 24=MH
  ! 25=WJ 26=UJ 27=CJ 28=LO 29=CY 30=BL 31=BO 32=VO 33=IO 34=TO 35=GC 36=AS
  ! 37=CL 38=MA 39=DG 40=BM 41=MC 42=OS 43=OH
  real    :: A_WS(MAXSP_WS),B_WS(MAXSP_WS)
  character(len=1) :: REFLOC_WS(MAXSP_WS)
  integer :: REFAGE_WS(MAXSP_WS)
  data A_WS/&
       &10.83,    13.27,    22.67,   29.286,    22.67,&
       &18.667,     25.0,   13.789,     10.0,     10.0,&
       &10.83,     10.0,    22.67,     10.0,     10.0,&
       &10.0,     10.0,   13.789,     10.0,     10.0,&
       &33.72545,    13.27,   29.286,    10.83,     10.0,&
       &10.0,     10.0,   10.976,   10.976,   10.976,&
       &10.976,   10.976,   10.976,   19.763,   19.763,&
       &19.763,   19.763,   19.763,   19.763,   10.976,&
       &11.56252,    13.92,   10.976/
  data B_WS/&
       &-0.10,    -0.04,    -0.17,   -0.071,    -0.17,&
       &-0.100,   -0.125,   -0.050,      0.0,      0.0,&
       &-0.10,      0.0,    -0.17,      0.0,      0.0,&
       &0.0,      0.0,   -0.050,      0.0,      0.0,&
       &-0.274509,    -0.04,   -0.071,    -0.10,      0.0,&
       &0.0,      0.0,   -0.071,   -0.071,   -0.071,&
       &-0.071,   -0.071,   -0.071,   -0.080,   -0.080,&
       &-0.080,   -0.080,   -0.080,   -0.080,   -0.071,&
       &-0.05586,    -0.13,   -0.071/
  data REFLOC_WS/&
       &'T',      'T',      'T',      'T',      'T',&
       &'T',      'B',      'T',      'T',      'T',&
       &'T',      'T',      'T',      'T',      'T',&
       &'T',      'T',      'T',      'T',      'T',&
       &'B',      'T',      'T',      'T',      'T',&
       &'T',      'T',      'B',      'B',      'B',&
       &'B',      'B',      'B',      'B',      'B',&
       &'B',      'B',      'B',      'B',      'B',&
       &'B',      'T',      'B'/
  data REFAGE_WS/&
       &50,       50,       50,       50,       50,&
       &50,       50,       50,       50,       50,&
       &50,       50,       50,       50,       50,&
       &50,       50,       50,       50,       50,&
       &100,       50,       50,       50,       50,&
       &50,       50,       50,       50,       50,&
       &50,       50,       50,       50,       50,&
       &50,       50,       50,       50,       50,&
       &100,       50,       50/

contains

  subroutine SICHG_SHARED(ISISP,SSITE,SIAGE)
    use VARCFG_MOD, only: CFG_MAXSP, CFG_VARIANTCD
    implicit none

    !  THIS ROUTINE TAKES THE SITE FROM THE STDINFO CARD AND/OR
    !  THE DEFAULT VALUE FROM SITSET, AND DETERMINES IF IT IS A
    !  BHA OR TTA SITE CURVE.  THE RETURN VARIABLE SIAGE REPRESENTS THE
    !  SPECIES BASE AGE + AGE2BH IF THE SITE SPECIES SITE CURVE
    !  IS A TTA CURVE AND SPECIES CURVE A BHA CURVE, AND SO ON.
    !  THEN, THE SITE FOR EACH SPECIES MAY BE ESTIMATED USING
    !  THE SITE SPECIES CURVE IN HTCALC.
    !  CALLED FROM **SITSET

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: ISISP
    real    :: SSITE,SIAGE(MAXSP)

    select case (CFG_VARIANTCD)
    case ('BM')
       call SET_AGES(A_BM,B_BM,REFLOC_BM,REFAGE_BM,[5])
    case ('EC')
       call SET_AGES(A_EC,B_EC,REFLOC_EC,REFAGE_EC,[12,31])
    case ('OP','PN')
       call SET_AGES(A_PN,B_PN,REFLOC_PN,REFAGE_PN,[20])
    case ('SO')
       call SET_AGES(A_SO,B_SO,REFLOC_SO,REFAGE_SO,[5])
    case ('WC')
       call SET_AGES(A_WC,B_WC,REFLOC_WC,REFAGE_WC,[20])
    case ('WS')
       call SET_AGES(A_WS,B_WS,REFLOC_WS,REFAGE_WS,[0])
    end select

  contains

    subroutine SET_AGES(A,B,REFLOC,REFAGE,METRIC)
      real, intent(in) :: A(:),B(:)
      character(len=1), intent(in) :: REFLOC(:)
      integer, intent(in) :: REFAGE(:),METRIC(:)
      integer :: DIFF,I
      real    :: SITE,AGE2BH

      do I = 1,CFG_MAXSP

         !  DETERMINE WHETHER YOU NEED TO SLIDE UP OR DOWN THE SITE LINE TO
         !  ADJUST FOR TOTAL AGE OR BREAST HIGH AGE

         DIFF = 0
         if (REFLOC(ISISP).eq.'T' .and. REFLOC(I).eq.'B') DIFF = -1
         if (REFLOC(ISISP).eq.'B' .and. REFLOC(I).eq.'T') DIFF = 1

         !  CONVERT THE SITE INDEX BETWEEN FEET AND METERS IF THE CURVES DIFFER

         SITE = SSITE
         if (all(METRIC.ne.ISISP) .and. any(METRIC.eq.I)) SITE = SSITE/3.281
         if (any(METRIC.eq.ISISP) .and. all(METRIC.ne.I)) SITE = SSITE*3.281

         AGE2BH = A(I) + B(I)*SITE
         if (CFG_VARIANTCD.eq.'SO') then
            if (I.eq.9)AGE2BH = 18.
            if (I.eq.27)AGE2BH = 2.
         end if
         SIAGE(I) = REFAGE(I) + AGE2BH*DIFF
      end do
    end subroutine SET_AGES

  end subroutine SICHG_SHARED

end module SICHG_SHARED_MOD
