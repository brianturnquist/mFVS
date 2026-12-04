!=======================================================!
!   Compute individual tree crown competition factors   !
!=======================================================!
! NC $Id$
! NC implementation of CCFCAL (MOD12 + SP10), renamed CCFCAL_NC. The NC
! BINDIMPL routine binds it to the dispatcher in dispatch/ccfcal_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module CCFCAL_NC_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_NC
  implicit none
  private
  public :: CCFCAL_NC

contains

  subroutine CCFCAL_NC(ISPC,D,H,JCR,P,LTHIN,CCFT,CRWDTH,MODE)
    use R6CRWD_MOD, only: R6CRWD
    use R5CRWD_MOD, only: R5CRWD
    use PLOT_MOD, only: IFOR
    implicit none

    !  THIS ROUTINE COMPUTES CROWN WIDTH AND CCF FOR INDIVIDUAL TREES.
    !  CALLED FROM DENSE, PRTRLS, SSTAGE, AND CVCW.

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

    !     CCF COEFFICIENTS FOR TREES THAT ARE GREATER THAN 10.0 IN. DBH:
    !      RD1 -- CONSTANT TERM IN CROWN COMPETITION FACTOR EQUATION,
    !             SUBSCRIPTED BY SPECIES
    !      RD2 -- COEFFICIENT FOR SUM OF DIAMETERS TERM IN CROWN
    !             COMPETITION FACTOR EQUATION,SUBSCRIPTED BY SPECIES
    !      RD3 -- COEFFICIENT FOR SUM OF DIAMETER SQUARED TERM IN
    !             CROWN COMPETITION EQUATION, SUBSCRIPTED BY SPECIES

    !     CCF COEFFICIENTS FOR TREES THAT ARE LESS THAN 10.0 IN. DBH:
    !      RDA -- MULTIPLIER.
    !      RDB -- EXPONENT.  CCF(I) = RDA * (DBH**RDB)

    !  CROWN WIDTH EQUATIONS FOR REGION 5:
    !  FROM WARBINGTON/LEVITAN & DIXON --- SEE DOCUMENTATION IN
    !                                      SUBROUTINE **R5CRWD**

    !  CROWN WIDTH EQUATIONS FOR REGION 6:
    !  FROM DONNELLY --- SEE DOCUMENTATION IN SUBROUTINE **R6CRWD**

    !  SPECIES ORDER:
    !  1=OC  2=SP  3=DF  4=WF  5=M   6=IC  7=BO  8=TO  9=RF 10=PP 11=OH 12=RW

    !  SOURCES OF CCF COEFFICIENTS:
    !     1 = PAINE AND HANN TABLE 2: DOUGLAS-FIR
    !     2 = PAINE AND HANN TABLE 2: SUGAR PINE
    !     3 = PAINE AND HANN TABLE 2: DOUGLAS-FIR
    !     4 = PAINE AND HANN TABLE 2: WHITE/GRAND FIR
    !     5 = PAINE AND HANN TABLE 2: MADRONE
    !     6 = PAINE AND HANN TABLE 2: INCENSE CEDAR
    !     7 = PAINE AND HANN TABLE 2: CALIFORNIA BLACK OAK
    !     8 = PAINE AND HANN TABLE 2: TANOAK
    !     9 = PAINE AND HANN TABLE 2: RED FIR
    !    10 = PAINE AND HANN TABLE 2: PONDEROSA PINE
    !    11 = PAINE AND HANN TABLE 2: TANOAK
    !    12 = PAINE AND HANN TABLE 2: REDWOOD (USE DOUGLAS-FIR)

    !      PAINE AND HANN, 1982. MAXIMUM CROWN WIDTH EQUATIONS FOR
    !        SOUTHWESTERN OREGON TREE SPECIES. RES PAP 46, FOR RES LAB
    !        SCH FOR, OSU, CORVALLIS. 20PP.

    ! Variables
    logical :: LTHIN
    real    :: RD1(MAXSP),RD2(MAXSP),RD3(MAXSP),RDA(MAXSP),RDB(MAXSP)
    real    :: CRWDTH,CCFT,P,H,D
    integer :: MODE,JCR,ISPC
    integer :: IDANUW
    logical :: LDANUW

    data RD1(1:MAXSP_TABLE)/&
         &.0388, .0392, .0388, .0690, .0212, .0194,&
         &.0204 , .0356, .0172, .0219, .0356, .0388/

    data RD2(1:MAXSP_TABLE)/&
         &.0269, .0180, .0269,  .0225, .0167, .0142,&
         &.0246, .0273, .00877, .0169, .0273, .0269/

    data RD3(1:MAXSP_TABLE)/&
         &.00466, .00207, .00466, .00183, .00330, .00261,&
         &.0074, .00524, .00112, .00325, .00524,  .00466/

    data RDA(1:MAXSP_TABLE)/&
         &0.009884, 0.007244, 0.017299, 0.015248, 0.011109,&
         &0.008915, 0.009187, 0.007875, 0.011402, 0.007813,&
         &0.011109, 0.017299/

    data RDB(1:MAXSP_TABLE)/&
         &1.6667,  1.8182,  1.5571,  1.7333,  1.7250,&
         &1.7800,  1.7600,  1.7360,  1.7560,  1.7780,&
         &1.7250,  1.5571/

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    IDANUW = JCR
    LDANUW = LTHIN

    !  INITIALIZE RETURN VARIABLES.

    CCFT = 0.
    CRWDTH = 0.

    !  COMPUTE CCF

    if (MODE.eq.1) then
       if (D .ge.1.0) then
          CCFT = RD1(ISPC)+D*RD2(ISPC)+D*D*RD3(ISPC)
       else if (D .gt.0.1) then
          CCFT = RDA(ISPC)*D**RDB(ISPC)
       else
          CCFT = .001
       end if
       CCFT = CCFT * P
    end if

    !  COMPUTE CROWN WIDTH

    if (MODE.eq.2) then
       if (IFOR.eq.4.or. IFOR.eq.7) go to 100
       call R5CRWD (ISPC,D,H,CRWDTH)
       go to 200

       !  REGION 6 CROWN WIDTH

       100 continue
       call R6CRWD (ISPC,D,H,CRWDTH)

       !  LIMIT CROWN WIDTH FOR PRINTING ON TREELIST.

       200 continue
       if (CRWDTH .gt.99.9) CRWDTH = 99.9
    end if

    return
  end subroutine CCFCAL_NC

end module CCFCAL_NC_MOD
