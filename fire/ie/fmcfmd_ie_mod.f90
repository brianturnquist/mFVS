!======================!
!   fire/ie : fmcfmd   !
!======================!
! FIRE-IE $Id$
! BC, IE, KT implementation of FMCFMD (SP11 + MOD14), renamed FMCFMD_IE. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/fmcfmd_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module FMCFMD_IE_MOD
  implicit none
  private
  public :: FMCFMD_IE

contains

  subroutine FMCFMD_IE (IYR, FMD)
    use ALGSLP_MOD, only: ALGSLP
    use FMCBA_BASE_MOD, only: NIFMHAB
    use FMDYN_MOD, only: FMDYN
    use DBCHK_MOD, only: DBCHK
    use FMFCOM_MOD, only: LARGE, SMALL, LUSRFM, LATFUEL, SLCHNG, SLCRIT
    use FMCOM_MOD, only: FMKOD, HARVYR, LDYNFM, PERCOV
    implicit none

    !     SINGLE-STAND VERSION
    !     CALLED FROM: FMBURN
    !  PURPOSE:
    !     THIS SUBROUTINE RETURNS TWO TYPES OF INFORMATION: THE FUEL MODEL
    !     THAT WOULD BE USED IF THE STATIC FUEL MODEL OPTION IS SELECTED
    !     (STORED AS IFMD(1), WITH A WEIGTH OF FWT(1)=1.0 AND THE CLOSEST
    !     THE CLOSEST FUEL MODELS (UP TO 4) AND THEIR WEIGHTINGS FOR USE
    !     BY THE DYNAMIC FUEL MODEL

    !  CALL LIST DEFINITIONS:
    !     FMD:     FUEL MODEL NUMBER

    !  COMMON BLOCK VARIABLES AND PARAMETERS:
    !     SMALL:   SMALL FUELS FROM DYNAMIC FUEL MODEL
    !     LARGE:   LARGE FUELS FROM DYNAMIC FUEL MODEL

    !.... PARAMETER INCLUDE FILES.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    !.... COMMON INCLUDE FILES.

    include 'CONTRL.f90'
    include 'ARRAYS.f90'

    !     LOCAL VARIABLE DECLARATIONS

    ! Variables
    integer :: ICLSS
    parameter(ICLSS = 14)

    integer :: IYR,FMD
    integer :: IPTR(ICLSS),ITYP(ICLSS)
    integer :: I,J,IDRY

    real    :: X(2),Y(2),WT1(2)
    real    :: XPTS(ICLSS,2),EQWT(ICLSS),AFWT
    logical :: DEBUG

    !     FIXED VALUES FOR INTERPOLATION FUNCTION

    data     Y / 0.0, 1.0 /

    !     THESE ARE THE INTEGER TAGS ASSOCIATED WITH EACH FIRE MODEL
    !     CLASS. THEY ARE RETURNED WITH THE WEIGHT

    data IPTR / 1,2,3,4,5,6,7,8,9,10,11,12,13,14 /

    !     THESE ARE 0 FOR REGULAR LINES, -1 FOR HORIZONTAL AND 1 FOR
    !     VERTICAL LINES. IF ANY OF THE LINES DEFINED BY XPTS() ARE OF
    !     AN UNUSUAL VARIETY, THIS MUST BE ENTERED HERE SO THAT
    !     SPECIAL LOGIC CAN BE INVOKED.  IN THIS CASE, ALL THE LINE
    !     SEGMENTS HAVE A |SLOPE| THAT IS > 0 AND LESS THAN INIF.

    data ITYP / ICLSS * 0 /

    !     XPTS: FIRST COLUMN ARE THE SMALL FUEL VALUES FOR EACH FIRE MODEL
    !       WHEN LARGE FUEL= 0 (I.E. THE X-INTERCEPT OF THE LINE). SECOND
    !       COLUMN CONTAINS THE LARGE FUEL VALUE FOR EACH FIRE MODEL WHEN
    !       SMALL FUEL=0 (I.E. THE Y-INTERCEPT OF THE LINE).

    data ((XPTS(I,J), J = 1,2), I = 1,ICLSS) /&
         &5., 15.,& ! FMD   1
         &5., 15.,& ! FMD   2
         &5., 15.,& ! FMD   3
         &5., 15.,& ! FMD   4
         &5., 15.,& ! FMD   5
         &5., 15.,& ! FMD   6
         &5., 15.,& ! FMD   7
         &5., 15.,& ! FMD   8
         &5., 15.,& ! FMD   9
         &15., 30.,& ! FMD  10 ! shares with 11
         &15., 30.,& ! FMD  11
         &30., 60.,& ! FMD  12 ! shares with 14
         &45.,100.,& ! FMD  13
         &30., 60./ ! FMD  14

    !     INITIALLY SET ALL MODELS OFF; NO TWO CANDIDATE MODELS ARE
    !     COLINEAR, AND COLINEARITY WEIGHTS ARE ZERO. IF TWO CANDIDATE
    !     MODELS ARE COLINEAR, THE WEIGHTS MUST BE SET, AND
    !     MUST SUM TO 1, WRT EACH OTHER

    do I = 1,ICLSS
       EQWT(I) = 0.0
    end do

    !     BEGIN ROUTINE

    call DBCHK (DEBUG,'FMCFMD',6,ICYC)

    if (DEBUG) write(JOSTND,1) ICYC,IYR,LUSRFM
    1 format(' FMCFMD CYCLE= ',I2,' IYR=',I5,' LUSRFM=',L5)

    !     IF USER-SPECIFIED FM DEFINITIONS, THEN WE ARE DONE.

    if (LUSRFM) return

    if (DEBUG) write(JOSTND,7) ICYC,IYR,HARVYR,LDYNFM,PERCOV,FMKOD,&
         &SMALL,LARGE
    7 format(' FMCFMD CYCLE= ',I2,' IYR=',I5,' HARVYR=',I5,&
         &' LDYNFM=',L2,' PERCOV=',F7.2,' FMKOD=',I4,&
         &' SMALL=',F7.2,' LARGE=',F7.2)

    !     SEE WHICH FUEL MODELS ARE ACTIVE. THE AMOUNT OF SMALL AND LARGE FUEL
    !     PRESENT CAN MODIFY THE CHOICE OF MODEL, AS CAN THE HABITAT TYPE OR
    !     WHEN THE LAST HARVEST ACTIVITY WAS DONE.
    !     FROM FAX FROM ELIZABETH REINHARDT

    !     THE ORIGINAL RULE FROM J.BROWN WAS:
    !       FMD = 9
    !       IF (PERCOV .LE. 40.0) FMD = 1
    !     HOWEVER, IT HAS BEEN ENHANCED WITH THE FOLLOWING CODE:

    IDRY = 0
    call NIFMHAB(IDRY)

    select case (IDRY)

    case (1) ! DRY GRASSY HABITAT CODES

       X(1) = 30.0
       X(2) = 50.0
       J = 2

       WT1(J) = ALGSLP(PERCOV,X,Y,2)
       WT1(J-1) = 1.0 - WT1(J)

       EQWT(1) = WT1(1)
       EQWT(9) = WT1(2)

    case (2) ! DRY SHRUBBY HABITAT CODES

       X(1) = 30.0
       X(2) = 50.0
       J = 2

       WT1(J) = ALGSLP(PERCOV,X,Y,2)
       WT1(J-1) = 1.0 - WT1(J)

       EQWT(2) = WT1(1)
       EQWT(9) = WT1(2)

    case default ! ALL OTHER HABITAT CODES

       EQWT(8) = 1.0

    end select

    !     END OF DETAILED LOW FUEL MODEL SELECTION

    !     DURING THE 5 YEARS AFTER AN ENTRY, AND ASSUMING THAT SMALL+LARGE
    !     ACTIVIVITY FUELS HAVE JUMPED BY 10%, THEN MODEL 11 AND 14 ARE
    !     CANDIDATE MODELS, SHARING WITH 10 AND 12 RESPECTIVELY. THE
    !     WEIGHT OF THE SHARED RELATIONSHIP DECLINES FROM PURE 11 INITIALLY,
    !     TO PURE 10 AFTER THE PERIOD EXPIRES. SIMILARLY, COMPUTE WEIGHT FOR
    !     MODEL 14 ACTIVITY FUELS, SHARED WITH CURRENT MODEL 12. THE
    !     RELATIONSHIP CHANGES IN THE SAME WAS AS THE 10/11 FUELS.

    AFWT = MAX(0.0, 1.0 - (IYR - HARVYR) / 5.0)
    if (SLCHNG .ge. SLCRIT .or. LATFUEL) then
       LATFUEL = .true.
       EQWT(11) = AFWT
       EQWT(14) = AFWT
       if (AFWT .le.0.0) LATFUEL = .false.
    end if
    if (.not. LATFUEL) AFWT = 0.0

    !     MODELS 10,12,13 ARE ALWAYS CANDIDATE MODELS FOR NATURAL FUELS
    !     OTHER MODELS ARE ALSO CANDIDATES, DEPENDING ON COVER TYPE, ETC

    EQWT(10) = 1.0 - AFWT
    EQWT(12) = 1.0 - AFWT
    EQWT(13) = 1.0

    !     CALL FMDYN TO RESOLVE WEIGHTS, SORT THE WEIGHTED FUEL MODELS
    !     FROM THE HIGHEST TO LOWEST, SET FMD (UGING THE HIGHEST WEIGHT)

    call FMDYN(SMALL,LARGE,ITYP,XPTS,EQWT,IPTR,ICLSS,LDYNFM,FMD)

    if (DEBUG) write (JOSTND,8) SLCHNG,FMD,LDYNFM
    8 format (' FMCFMD, SLCHNG=', F5.1, ' FMD=',I4,' LDYNFM=',L2)

    return
  end subroutine FMCFMD_IE

end module FMCFMD_IE_MOD
