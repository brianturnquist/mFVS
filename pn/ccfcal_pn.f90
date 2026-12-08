!=======================================================!
!   Compute individual tree crown competition factors   !
!=======================================================!
! PN $Id$
! OP, PN implementation of CCFCAL (MOD12 + SP10), renamed CCFCAL_PN. Each of
! these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/ccfcal_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module CCFCAL_PN_MOD
  implicit none
  private
  public :: CCFCAL_PN

contains

  subroutine CCFCAL_PN(ISPC,D,H,JCR,P,LTHIN,CCFT,CRWDTH,MODE)
    use R6CRWD_MOD, only: R6CRWD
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

    !  DEFINITIONS OF TERMS IN CCF EQUATION:
    !      RD1 -- CONSTANT TERM SUBSCRIPTED BY SPECIES.
    !      RD2 -- DIAMETER TERM SUBSCRIPTED BY SPECIES.
    !      RD3 -- DIAMETER SQUARED TERM SUBSCRIPTED BY SPECIES.
    !             NOTE: D=1.0 IS USED FOR D-SQUARED IF D LE 1.0 INCHES

    !  VARIANT SPECIES ORDER:
    !                1=SF,  2=WF,  3=GF,  4=AF,  5=RF,  6=SS,  7=NF,  8=YC,
    !                9=IC, 10=ES, 11=LP, 12=JP, 13=SP, 14=WP, 15=PP, 16=DF,
    !               17=RW, 18=RC, 19=WH, 20=MH, 21=BM, 22=RA, 23=WA, 24=PB,
    !               25=GC, 26=AS, 27=CW, 28=WO, 29=J , 30=LL, 31=WB, 32=KP,
    !               33=PY, 34=DG, 35=HT, 36=CH, 37=WI, 38=  , 39=OT

    !  CCF EQUATIONS ORDER:
    !     1 = SMITH TABLE 1:
    !     2 = PAINE AND HANN TABLE 2: WHITE AND GRAND FIR
    !     3 = PAINE AND HANN TABLE 2: NOBLE FIR
    !     4 = PAINE AND HANN TABLE 2: RED FIR
    !     5 = PAINE AND HANN TABLE 2: INCENSE-CEDAR
    !     6 = SMITH TABLE 1; RITCHIE AND HANN TABLE 2:
    !     7 = SMITH TABLE 1:
    !     8 = SMITH TABLE 1; RITCHIE AND HANN TABLE 2:
    !     9 = NORTHERN IDAHO VARIANT INT-133 TABLE 8: LODGEPOLE PINE
    !    10 = SMITH TABLE 1:
    !    11 = PAINE AND HANN TABLE 2: WESTERN WHITE PINE
    !    12 = PAINE AND HANN TABLE 2: DOUGLAS-FIR
    !    13 = SMITH TABLE 1; RITCHIE AND HANN TABLE 2:
    !    14 = PAINE AND HANN TABLE 2: WESTERN HEMLOCK
    !    15 = PAINE AND HANN TABLE 2: CHINQUAPIN
    !    16 = SMITH TABLE 1; RITCHIE AND HANN TABLE 2:
    !    17 = PAINE AND HANN TABLE 2: OREGON WHITE OAK
    !    18 = SMITH TABLE 1; RITCHIE AND HANN TABLE 2:
    !    19 = PAINE AND HANN TABLE 2: PONDEROSA PINE

    !  SOURCES OF COEFFICIENTS:
    !      PAINE AND HANN, 1982. MAXIMUM CROWN WIDTH EQUATIONS FOR
    !        SOUTHWESTERN OREGON TREE SPECIES. RES PAP 46, FOR RES LAB
    !        SCH FOR, OSU, CORVALLIS. 20PP.
    !      RITCHIE AND HANN, 1985. EQUATIONS FOR PREDICTING BASAL AREA
    !        INCREMENT IN DOUGLAS-FIR AND GRAND FIR. RES PAP 51, FOR RES
    !        LAB SCH FOR, OSU, CORVALLIS. 9PP. (TABLE 2 PG 8)
    !      SMITH 1966. STUDIES OF CROWN DEVELOPMENT ARE IMPROVING CANADIAN
    !        FOREST MANAGEMENT. PROCEEDINGS, SIXTH WORLD FORESTRY CONGRESS.
    !        MADRID, SPAIN. VOL 2:2309-2315. (TABLES 1 & 2, PG 2310)

    ! Variables
    logical :: LTHIN
    real    :: RD1(19),RD2(19),RD3(19),CRWDTH,CCFT,P,H,D
    integer :: INDCCF(39),ISPC,IC,MODE,JCR
    integer :: IDANUW
    logical :: LDANUW

    data INDCCF/&
         &1,  2,  2,  3,  4,  8,  3,  5,  5,  7,&
         &10, 19, 19, 11, 19, 12, 12, 13, 14, 14,&
         &15, 16, 16, 17, 15, 17, 18, 17,  6, 19,&
         &9,  9,  6, 15, 17, 15, 15, 10, 10    /
    data RD1/&
         &1.01420E-1, 6.90403E-2, 2.45276E-2, 1.72000E-2, 1.94415E-2,&
         &3.18054E-2, 2.88484E-2, 7.61779E-2,    0.01925, 2.20871E-2,&
         &1.85728E-2, 3.87616E-2, 2.88484E-2, 3.75770E-2, 1.60051E-2,&
         &1.15394E-1, 1.70887E-2, 4.50757E-4, 2.19000E-2 /
    data RD2/&
         &4.32725E-2, 2.24682E-2, 1.14741E-2, 0.87600E-2, 1.42461E-2,&
         &2.15065E-2, 1.73091E-2, 4.21908E-2,    0.01676, 2.52424E-2,&
         &1.46210E-2, 2.68821E-2, 2.37999E-2, 2.32893E-2, 1.66659E-2,&
         &4.41381E-2, 2.13617E-2, 2.92090E-3, 1.68000E-2 /
    data RD3/&
         &4.61575E-3, 1.82799E-3, 1.34190E-3, 1.12000E-3, 2.60979E-3,&
         &3.63562E-3, 2.59636E-3, 5.84180E-3,    0.00365, 7.21210E-3,&
         &2.87750E-3, 4.66086E-3, 4.90874E-3, 3.60853E-3, 4.33848E-3,&
         &4.22070E-3, 6.67579E-3, 4.73186E-3, 3.25000E-3 /

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    IDANUW = JCR
    LDANUW = LTHIN

    !  INITIALIZE RETURN VARIABLES.

    CCFT = 0.
    CRWDTH = 0.

    !  COMPUTE CCF

    if (MODE.eq.1) then
       IC = INDCCF(ISPC)
       if (D .ge.1.0) then
          CCFT = RD1(IC) + RD2(IC)*D + RD3(IC)*D**2
       else
          CCFT = D * (RD1(IC)+RD2(IC)+RD3(IC))
       end if
       if (CCFT .lt.0.001) CCFT = 0.001
       CCFT = CCFT * P
    end if

    !  COMPUTE CROWN WIDTH

    if (MODE.eq.2) then
       call R6CRWD (ISPC,D,H,CRWDTH)
       if (CRWDTH .gt.99.9) CRWDTH = 99.9
    end if

    return
  end subroutine CCFCAL_PN

end module CCFCAL_PN_MOD
