!=======================================!
!   Estimate tree age and site height   !
!=======================================!
! CS $Id$
! CS, LS implementation of FINDAG (MOD12 + SP10), renamed FINDAG_CS. Each of
! these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/findag_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module FINDAG_CS_MOD
  implicit none
  private
  public :: FINDAG_CS

contains

  subroutine FINDAG_CS(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX,HTMAX1,HTMAX2,&
       &DEBUG)
    use HTCALC_MOD, only: HTCALC
    implicit none

    !  THIS ROUTINE FINDS EFFECTIVE TREE AGE
    !  CALLED FROM **COMCUP
    !  CALLED FROM **CRATET

    ! Common blocks
    include 'PRGPRM.f90'
    include 'CONTRL.f90'
    include 'ARRAYS.f90'
    include 'PLOT.f90'

    !  DECLARATIONS

    ! Variables
    logical :: DEBUG
    integer :: I,ISPC,MODE0,IVAR
    real    :: D1,D2,SITAGE,SITHT,AGMAX,HTMAX1,HTMAX2
    real    :: HTG1,H,YRS,HTMAX,AGET
    real    :: RDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = AGMAX
    RDANUW = D1
    RDANUW = D2
    RDANUW = HTMAX1
    RDANUW = HTMAX2
    RDANUW = SITHT

    HTG1 = 0.

    !   CALL HTCALC TO CALCULATE AGE BASED ON INITIAL TREE HEIGHT

    MODE0 = 0
    !   IVAR SELECTS THE VARIANT EQUATIONS IN HTCALC (1 = LS, 2 = CS)
    if (VARACD .eq. 'LS') then
       IVAR = 1
    else
       IVAR = 2
    end if
    YRS = 10.0
    AGET = 0.0
    HTMAX = 0.0

    if (DEBUG) write(JOSTND,*) 'in findag before call to htcalc'
    if (DEBUG) write(JOSTND,*) 'params: ',&
         &' MODE0,IVAR,ISPC,SITEAR(ISPC),YRS,H,AGET,HTMAX,HTG1'
    if (DEBUG) write(JOSTND,*)&
         &' values: ',MODE0,IVAR,ISPC,SITEAR(ISPC),YRS,H,AGET,HTMAX,HTG1

    call HTCALC (MODE0,IVAR,ISPC,SITEAR(ISPC),YRS,H,AGET,HTMAX,&
         &HTG1,JOSTND,DEBUG)

    !  IF H >= HTMAX THEN CALCULATE AGE BASED ON HTMAX - 1. FT.
    !  THE FORMULA FOR AGE IS UNSTABLE FOR HEIGHTS >= HTMAX.

    if (HTMAX-H.le.1.) then
       H = HTMAX - 1.1
       call HTCALC (MODE0,IVAR,ISPC,SITEAR(ISPC),YRS,H,AGET,HTMAX,&
            &HTG1,JOSTND,DEBUG)
    end if

    SITAGE = AGET

    if (DEBUG)write(JOSTND,91200)I,ISPC,AGET,H
    91200 format(' FINDAG - I,ISPC,AGE,H ',2I5,2F10.2)

    if (DEBUG)write(JOSTND,50)
    50 format(' LEAVING SUBROUTINE FINDAG')

    return
  end subroutine FINDAG_CS
    !**END OF CODE SEGMENT

end module FINDAG_CS_MOD
