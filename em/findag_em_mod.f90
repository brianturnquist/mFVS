!=======================================!
!   Estimate tree age and site height   !
!=======================================!
! EM $Id$
! EM implementation of FINDAG (MOD12 + SP10), renamed FINDAG_EM. The EM
! BINDIMPL routine binds it to the dispatcher in dispatch/findag_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module FINDAG_EM_MOD
  implicit none
  private
  public :: FINDAG_EM

contains

  subroutine FINDAG_EM(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX,HTMAX1,HTMAX2,&
       &DEBUG)
    use VARCFG_MOD, only: CFG_MAXSP
    use POTHTG_MOD, only: POTHTG
    use ARRAYS_MOD, only: ABIRTH, DBH
    use PLOT_MOD, only: ISISP, SITEAR
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    !  THIS ROUTINE SETS EFFECTIVE TREE AGE BASED ON INPUT VARIABLE(S)
    !  SUCH AS TREE HEIGHT.  IN EM, AGE IS CALCULATED FOR THE ORIGINAL
    !  SPECIES WB, WL, DF, LP, ES, AF, PP, AND OS, ALSO THE ADDED SPECIES
    !  AS AND PB
    !  CALLED FROM **CRATET
    !  CALLED FROM **COMCUP

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG
    integer :: I,ISPC
    real    :: H,SI100,SI50,PHTG
    real    :: D1,D2,SITAGE,SITHT,AGMAX,HTMAX1,HTMAX2
    real    :: RDANUW

    !  SPECIES ORDER:
    !   1=WB,  2=WL,  3=DF,  4=LM,  5=LL,  6=RM,  7=LP,  8=ES,
    !   9=AF, 10=PP, 11=GA, 12=AS, 13=CW, 14=BA, 15=PW, 16=NC,
    !  17=PB, 18=OS, 19=OH

    !  SPECIES EXPANSION
    !  LM USES IE LM (ORIGINALLY FROM TT VARIANT)
    !  LL USES IE AF (ORIGINALLY FROM NI VARIANT)
    !  RM USES IE JU (ORIGINALLY FROM UT VARIANT)
    !  AS,PB USE IE AS (ORIGINALLY FROM UT VARIANT)
    !  GA,CW,BA,PW,NC,OH USE IE CO (ORIGINALLY FROM CR VARIANT)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = AGMAX
    RDANUW = D1
    RDANUW = D2
    RDANUW = HTMAX1
    RDANUW = HTMAX2
    RDANUW = SITAGE
    RDANUW = SITHT

    if (DEBUG)write(JOSTND,*)' ENTERING FINDAG'
    if (DEBUG)write(JOSTND,91201)SITEAR(1:CFG_MAXSP)
    91201 format(' SITEAR =',10(11F10.4,/' ',8X))

    !  AT THIS POINT PRODUCE A SITE INDEX FOR THE SPECIES
    !   SPECIES   BASE YR   REF
    !     WB       100      ALEXANDER TACKLE AND DAHMS REDUCED TO .75
    !     DF        50      MONSERUD
    !     LP       100      ALEXANDER TACKLE AND DAHMS
    !     AF       100      ALEXANDER
    !     ES       100      ALEXANDER
    !     PP       100      MEYER  BULL 630
    !      ALL OTHERS PRODUCE A HTG OF 0.0

    ! THIS MAY REQUIRE AN EARLIER CONVERSION TO A 50 YR BASE STD INDEX
    ! PRODUCED FROM PFISTER HABS OF MONTANA
    ! THEN 50YR BASE = 1.0096 + .6279*SI100

    SI100 = 0.0
    SI50 = 0.0
    if (ISPC .eq.3) then
       SI50 = 1.0096 + 0.6279 * SITEAR(ISISP)
       if (ISISP .eq.3)SI50 = SITEAR(ISISP)
    end if
    if (ISPC .eq.1.or. (ISPC.ge.7.and. ISPC.le.10)) then
       SI100 = SITEAR(ISISP)
       if (ISISP .eq.3) SI100 = (SITEAR(ISISP) - 1.0096) / 0.6279
    end if
    if ((ISPC .eq.2) .or. (ISPC .eq.18)) SI100 = SITEAR(ISPC)

    !  CALL  POTHTG TO CALCULATE EFFECTIVE TREE AGE
    !  THE ABIRTH ARRAY IS SET IN POTHTG

    call POTHTG(I,ISPC,H,SI50,SI100,PHTG,DEBUG)

    if (DEBUG)write(JOSTND,91200)I,ISPC, SI100, H, DBH(I), ABIRTH(I)
    91200 format(' IN FINDAG--I,ISPC, SI100, H, DBH, ABIRTH= ',2I5,4F10.2)

    if (DEBUG)write(JOSTND,50)ICYC
    50 format(' LEAVING SUBROUTINE FINDAG  CYCLE =',I5)

    return
  end subroutine FINDAG_EM
    !**END OF CODE SEGMENT

end module FINDAG_EM_MOD
