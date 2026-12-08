!===================================!
!   Read structural stage options   !
!===================================!
! BASE $Id$
! Checked home of KSSTAG (MOD13e). Internal callers import it from this module,
! so the compiler checks its arguments; base/ksstag.f90 keeps the legacy
! external procedure.
module KSSTAG_MOD
  use VARCFG_MOD, only: CFG_LMETRICVAR
  implicit none
  private
  public :: KSSTAG

contains

  subroutine KSSTAG (IPRINT,KEYWRD,LNOTBK,ARRAY,LKECHO)
    use METRIC_MOD, only: CMTOIN, INTOCM, HATOACR, ACRTOHA
    use SSTGMC_MOD, only: LCALC, LPRNT, CCMIN, GAPPCT, PCTSMX, SAWDBH, SSDBH, TPAMIN
    implicit none

    !   THIS SUBROUTINE PROCESSES THE KEYWORD FOR THE STAND STRUCTURAL
    !   CLASSES CALCULATIONS.  SEE SUBROUTINE SSTAGE.

    !   N.L.CROOKSTON - INT MOSCOW - JUNE 1996 AND WITH
    !   A.R.STAGE - INT MOSCOW - JUNE 1997

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    character(len=8) :: KEYWRD
    real    :: ARRAY(12)
    integer :: IPRINT
    logical :: LNOTBK(12),LKECHO

    !     TURN ON THE CALCULATIONS.

    LCALC = .true.

    !     PROCESS THE KEYWORD FOR THE STRUCTURAL STAGE ROUTINE.

    !     IF THE FIRST FIELD CONTAINS A CHARACTER, THEN WE ARE PRINTING.

    if (LNOTBK(1)) then
       if (ARRAY(1).eq.0) then
          LPRNT = .false.
       else
          LPRNT = .true.
       end if
    end if
    if (LPRNT) then
       ARRAY(1) = 1.
    else
       ARRAY(1) = 0.
    end if

    !     THE PERCENTAGE OF A TREE HEIGHT THAT A GAP MUST EXCEED.

    if (LNOTBK(2)) GAPPCT = ARRAY(2)

    !     THE DBH BREAK BETWEEN SEEDLING/SAPLINGS AND POLE-SIZED TREES

    if (CFG_LMETRICVAR) then
       if (LNOTBK(3)) SSDBH = ARRAY(3) * CMtoIN
       if (LNOTBK(4)) SAWDBH = ARRAY(4) * CMtoIN
    else
       if (LNOTBK(3)) SSDBH = ARRAY(3)
       !     THE DBH BREAK BETWEEN POLES-SIZED TREES AND LARGE (OLDER)

       if (LNOTBK(4)) SAWDBH = ARRAY(4)
    end if

    !     THE MINIMUM COVER PERCENT TO QUALIFY A POTENTIAL STRATUM.

    if (LNOTBK(5)) CCMIN = ARRAY(5)

    !     THE MINIMUM TREES/ACRE THAT MUST BE EXCEEDED FOR A STAND
    !     THAT HAS LESS THAN 5% COVER TO BE CLASSIFIED STAND INIT.

    if (CFG_LMETRICVAR) then
       if (LNOTBK(6)) TPAMIN = ARRAY(6) / HAtoACR
    else
       if (LNOTBK(6)) TPAMIN = ARRAY(6)
    end if

    !     THE PERCENTAGE OF THE MAXIMUM STAND DENSITY INDEX THAT MUST
    !     BE EXCEEDED FOR A STAND TO BE CLASSIFIED STEM EXCLUSION
    !     RATHER THAN STAND INITIATION

    if (LNOTBK(7)) PCTSMX = ARRAY(7)

    if (CFG_LMETRICVAR) then
       if (LKECHO)write (IPRINT,9200) KEYWRD,ARRAY(1),GAPPCT,&
            &SSDBH*INtoCM,SAWDBH*INtoCM,CCMIN,&
            &TPAMIN / ACRtoHA,PCTSMX
       9200 format (/A8,'   STAND STRUCTURAL CLASSES WILL BE ',&
            &'COMPUTED.'/T12,&
            &'OUTPUT PRINTING CODE = ',F3.0,' (0=NO OUTPUT, 1=PRINT)'/T12,&
            &'THE PERCENTAGE OF A TREE HEIGHT THAT A GAP MUST EXCEED =',&
            &T76,F6.1/T12,&
            &'THE DBH BREAK BETWEEN SEEDLING/SAPLINGS AND ',&
            &'POLE-SIZED TREES =',T76,F6.1/T12,&
            &'THE DBH BREAK BETWEEN POLE-SIZED AND LARGE, OLDER, TREES =',&
            &T76,F6.1/T12,&
            &'THE MINIMUM COVER PERCENT TO QUALIFY A POTENTIAL STRATUM =',&
            &T76,F6.1/T12,&
            &'THE MINIMUM TREE/HA TO BE CLASSIFIED STAND INITIATION =',&
            &T76,F6.1/T12,&
            &'THE MINIMUM PERCENT OF MAXSDI TO BE CLASSIFIED ',&
            &'STEM EXCLUSION =',T76,F6.1)
    else
       if (LKECHO)write (IPRINT,200) KEYWRD,ARRAY(1),GAPPCT,SSDBH, &
            & SAWDBH,CCMIN,TPAMIN,PCTSMX
       200 format (/A8,'   STAND STRUCTURAL CLASSES WILL BE ', &
            & 'COMPUTED.'/T12, &
            & 'OUTPUT PRINTING CODE = ',F3.0,' (0=NO OUTPUT, 1=PRINT)'/T12, &
            & 'THE PERCENTAGE OF A TREE HEIGHT THAT A GAP MUST EXCEED =', &
            & T76,F6.1/T12, &
            & 'THE DBH BREAK BETWEEN SEEDLING/SAPLINGS AND ', &
            & 'POLE-SIZED TREES =',T76,F6.1/T12, &
            & 'THE DBH BREAK BETWEEN POLE-SIZED AND LARGE, OLDER, TREES =', &
            & T76,F6.1/T12, &
            & 'THE MINIMUM COVER PERCENT TO QUALIFY A POTENTIAL STRATUM =', &
            & T76,F6.1/T12, &
            & 'THE MINIMUM TREE/ACRE TO BE CLASSIFIED STAND INITIATION =', &
            & T76,F6.1/T12, &
            & 'THE MINIMUM PERCENT OF MAXSDI TO BE CLASSIFIED ', &
            & 'STEM EXCLUSION =',T76,F6.1)
    end if
    return
  end subroutine KSSTAG

end module KSSTAG_MOD
