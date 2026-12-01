!=======================================!
!   Estimate tree age and site height   !
!=======================================!
! CA $Id$
! CA, OC implementation of FINDAG (MOD12 + SP10), renamed FINDAG_CA. Each of
! these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/findag_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module FINDAG_CA_MOD
  implicit none
  private
  public :: FINDAG_CA

contains

  subroutine FINDAG_CA(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX,HTMAX1,HTMAX2,&
       &DEBUG)
    use HTCALC_MOD, only: HTCALC
    implicit none

    !  THIS ROUTINE FINDS EFFECTIVE TREE AGE BASED ON INPUT VARIABLE(S)
    !  CALLED FROM ***COMCUP
    !  CALLED FROM ***CRATET
    !  CALLED FROM ***HTGF
    !  CALLS ***HTCALC

    ! Common blocks
    include 'PRGPRM.f90'
    include 'CONTRL.f90'
    include 'ARRAYS.f90'
    include 'PLOT.f90'

    !  LOCAL VARIABLE DEFINITIONS:

    !  INCRNG = HAS A VALUE OF 1 WHEN THE SITE CURVE HAS BEEN MONOTONICALLY
    !           INCREASING IN PREVIOUS ITERATIONS.
    !   OLDHG = HEIGHT GUESS FROM PREVIOUS ITERATION.

    !  DECLARATIONS

    ! Variables
    integer :: I,ISPC,INCRNG
    logical :: DEBUG
    real    :: AGEMAX(MAXSP),AGMAX,AG,DIFF,H,HGUESS,SINDX,TOLER
    real    :: SITAGE,SITHT,D1,D2,HTMAX1,HTMAX2
    real    :: RDANUW,OLDHG

    !  DATA STATEMENTS

    data AGEMAX/ MAXSP*200. /

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = D1
    RDANUW = D2
    RDANUW = HTMAX1
    RDANUW = HTMAX2

    !  INITIALIZATIONS

    TOLER = 2.0
    SINDX = SITEAR(ISPC)
    AGMAX = AGEMAX(ISPC)
    if (IFOR .le.5) AGMAX = 400.
    AG = 2.0

    ! R5 USE DUNNING/LEVITAN SITE CURVE.
    ! R6 USE **HTCALC** SITE CURVES.
    ! SPECIES DIFFERENCES ARE ARE ACCOUNTED FOR BY THE SPECIES
    ! SPECIFIC SITE INDEX VALUES WHICH ARE SET AFTER KEYWORD PROCESSING.

    INCRNG = 0
    HGUESS = 0.
    75 continue
    OLDHG = HGUESS

    call HTCALC(IFOR,SINDX,ISPC,AG,HGUESS,JOSTND,DEBUG)

    if (DEBUG)write(JOSTND,91200)I,IFOR,AG,HGUESS,H
    91200 format(' IN GUESS AN AGE--I,IFOR,AGE,HGUESS,H ',2I5,3F10.2)

    !  AVOID NEGATIVE PREDICTED HEIGHTS AT SMALL AGES FROM SOME SI CURVES
    !  GED 4/20/18

    if (HGUESS .lt.1.)go to 175

    DIFF = ABS(HGUESS-H)
    if (DIFF .le. TOLER .or. H .lt. HGUESS) then
       SITAGE = AG
       SITHT = HGUESS
       if (DEBUG) then
          write(JOSTND, *)' DIFF,TOLER,H,HGUESS,AG,SITAGE,SITHT= ',&
               &DIFF,TOLER,H,HGUESS,AG,SITAGE,SITHT
       end if
       go to 30
    end if

    !  SOME SITE CURVES DECREASE AT THE START BEFORE INCREASING. IF DECREASING,
    !  KEEP GOING; IF SITE CURVE WAS INCREASING, BUT NOW HAS FLATTENED OFF, STOP
    !  THE ITERATION GED 04/19/18

    DIFF = (HGUESS-OLDHG)
    if (OLDHG.ne.0.0.and. DIFF.ge.0.05) INCRNG = 1
    if (DEBUG)write(JOSTND,*)' IN FINDAG OLDHG,DIFF,INCRNG= ',&
         &OLDHG,DIFF,INCRNG
    if (INCRNG.eq.1.and. DIFF .lt.0.05) then
       SITAGE = AG
       SITHT = HGUESS
       if (DEBUG) then
          write(JOSTND, *)' SITE CURVE FLAT OLDHG,AG,HGUESS,SITAGE,',&
               &'SITHT= ',OLDHG,AG,HGUESS,SITAGE,SITHT
       end if
       go to 30
    end if

    175 continue
    AG = AG + 2.

    if (AG .gt. AGMAX) then

       !  H IS TOO GREAT AND MAX AGE IS EXCEEDED

       SITAGE = AGMAX
       SITHT = H
       go to 30
    else
       go to 75
    end if

    30 continue
    if (DEBUG)write(JOSTND,50)I,SITAGE,SITHT
    50 format(' LEAVING SUBROUTINE FINDAG  I,SITAGE,SITHT =',&
         &I5,2F10.3)

    return
  end subroutine FINDAG_CA
    !**END OF CODE SEGMENT

end module FINDAG_CA_MOD
