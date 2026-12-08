!===============================================!
!   Compute crown competition and crown width   !
!===============================================!
! TT and UT share the CCF equations with native coefficient and break tables.
! Source: tt/ccfcal.f and ut/ccfcal.f.
module CCFCAL_SHARED_MOD
  implicit none
  private
  public :: CCFCAL_SHARED

contains

  subroutine CCFCAL_SHARED(ISPC,D,H,JCR,P,LTHIN,CCFT,CRWDTH,MODE)
    use CONTRL_MOD, only: VARACD
    implicit none

    !  THIS ROUTINE COMPUTES CROWN WIDTH AND CCF FOR INDIVIDUAL TREES.
    !  CALLED FROM DENSE, REGENT, PRTRLS, SSTAGE, AND CVCW.

    !  ARGUMENT DEFINITIONS:
    !    ISPC = NUMERIC SPECIES CODE
    !       D = DIAMETER AT BREAST HEIGHT
    !       H = TOTAL TREE HEIGHT
    !     JCR = CROWN RATIO IN PERCENT (0-100)
    !       P = TREES PER ACRE
    !   LTHIN = .TRUE. IF THINNING HAS JUST OCCURRED
    !         = .FALSE. OTHERWISE
    !    CCFT = CCF REPRESENTED BY THIS TREE
    !  CRWDTH = CROWN WIDTH OF THIS TREE
    !    MODE = 1 IF ONLY NEED CCF RETURNED
    !           2 IF ONLY NEED CRWDTH RETURNED

    ! Common blocks
    include 'PRGPRM.f90'

    !  DIMENSION AND DATA STATEMENTS FOR INTERNAL VARIABLES.

    !     CCF COEFFICIENTS FOR TREES THAT ARE GREATER THAN OR
    !     EQUAL TO 1.0 IN. DBH:
    !      RD1 -- CONSTANT TERM IN CROWN COMPETITION FACTOR EQUATION,
    !             SUBSCRIPTED BY SPECIES
    !      RD2 -- COEFFICIENT FOR SUM OF DIAMETERS TERM IN CROWN
    !             COMPETITION FACTOR EQUATION,SUBSCRIPTED BY SPECIES
    !      RD3 -- COEFFICIENT FOR SUM OF DIAMETER SQUARED TERM IN
    !             CROWN COMPETITION EQUATION, SUBSCRIPTED BY SPECIES

    !     CCF COEFFICIENTS FOR TREES THAT ARE LESS THAN 1.0 IN. DBH AND
    !     GREATER THAN 0.10 IN. DBH:
    !      RDA -- MULTIPLIER.
    !      RDB -- EXPONENT.  CCF(I) = RDA*DBH**RDB

    logical :: LTHIN
    real    :: CRWDTH,CCFT,P,H,D,BREAK
    integer :: MODE,JCR,ISPC
    real    :: RDANUW
    logical :: LDANUW
    integer :: IDANUW

    real    :: RD1,RD2,RD3,RDA,RDB,RD(5)
    logical :: LINEAR,PP_SMALL

    ! TT coefficients in native species order. Each row is RD1, RD2, RD3, RDA, RDB.
    real, parameter :: RD_TT(5,18) = reshape([&
         &  .01925,    .0168,   .00365, 0.009187,   1.7600, &
         &  .01925,    .0168,   .00365, 0.009187,   1.7600, &
         &     .11,    .0333,   .00259, 0.017299,   1.5571, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &     .03,    .0173,   .00259, 0.007875,   1.7360, &
         &     .03,    .0238,   .00490, 0.008915,   1.7800, &
         &  .01925,    .0168,   .00365, 0.009187,   1.7600, &
         &     .03,    .0173,   .00259, 0.007875,   1.7360, &
         &     .03,    .0216,   .00405, 0.011402,   1.7560, &
         &     .03,    .0180,   .00281, 0.007813,   1.7680, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &   .0204,    .0246,    .0074,      0.0,      0.0, &
         &     .03,    .0238,   .00490, 0.008915,   1.7800, &
         &     .03,    .0215,   .00363, 0.011109,   1.7250, &
         &   .0204,    .0246,    .0074,      0.0,      0.0, &
         &  .01925,    .0168,   .00365, 0.009187,   1.7600, &
         &     .03,    .0215,   .00363, 0.011109,   1.7250],[5,18])

    ! UT coefficients in native species order. Each row is RD1, RD2, RD3, RDA, RDB.
    real, parameter :: RD_UT(5,24) = reshape([&
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &     .11,    .0333,   .00259, 0.017299,   1.5571, &
         &     .04,    .0270,   .00405, 0.015248,   1.7333, &
         &     .03,    .0173,   .00259, 0.007875,   1.7360, &
         &     .03,    .0238,   .00490, 0.008915,   1.7800, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &     .03,    .0173,   .00259, 0.007875,   1.7360, &
         &     .03,    .0216,   .00405, 0.011402,   1.7560, &
         &     .03,    .0180,   .00281, 0.007813,   1.7680, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &     .03,    .0215,   .00363, 0.011109,   1.7250, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &     .03,    .0215,   .00363, 0.011109,   1.7250, &
         &     .03,    .0215,   .00363, 0.011109,   1.7250, &
         &   .0204,    .0246,    .0074,       0.,       0., &
         &   .0204,    .0246,    .0074,       0.,       0., &
         &     .03,    .0215,   .00363, 0.011109,   1.7250, &
         &  .01925,   .01676,   .00365, 0.009187,   1.7600, &
         &     .03,    .0215,   .00363, 0.011109,   1.7250],[5,24])

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = H
    IDANUW = JCR
    IDANUW = MODE
    LDANUW = LTHIN

    !  INITIALIZE RETURN VARIABLES.

    CCFT = 0.
    CRWDTH = 0.
    ! The hardwoods use a linear extrapolation below the breakpoint.
    ! TT ponderosa pine retains its power equation below 0.1 inch.
    PP_SMALL = .false.
    BREAK = 1.
    if (VARACD.eq.'TT') then
       RD = RD_TT(:,ISPC)
       LINEAR = ISPC.eq.13.or.ISPC.eq.16
       PP_SMALL = ISPC.eq.10
       if (PP_SMALL.or.ISPC.eq.15.or.ISPC.eq.18) BREAK = 10.
    else
       RD = RD_UT(:,ISPC)
       LINEAR = ISPC.eq.20.or.ISPC.eq.21
       if ((ISPC.ge.17.and.ISPC.le.19).or.ISPC.eq.22) BREAK = 10.
    end if
    RD1 = RD(1)
    RD2 = RD(2)
    RD3 = RD(3)
    RDA = RD(4)
    RDB = RD(5)

    if (D .ge. BREAK) then
       CCFT = RD1 + D*RD2 + D*D*RD3
    else if (D .gt.0.1) then
       if (LINEAR) then
          CCFT = D * (RD1+RD2+RD3)
       else
          CCFT = RDA * (D**RDB)
       end if
    else
       if (LINEAR) then
          CCFT = D * (RD1+RD2+RD3)
       else if (PP_SMALL) then
          CCFT = RDA * (D**RDB)
       else
          CCFT = 0.001
       end if
    end if

    !  COMPUTE CROWN WIDTH

    CRWDTH = SQRT(CCFT/0.001803)
    if (CRWDTH .gt.99.9) CRWDTH = 99.9

    CCFT = CCFT * P

    return
  end subroutine CCFCAL_SHARED

end module CCFCAL_SHARED_MOD
