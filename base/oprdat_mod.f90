!======================================!
!   Read additional activity records   !
!======================================!
! BASE $Id$
! Checked home of OPRDAT (MOD13b). Internal callers import it from this module,
! so the compiler checks its arguments; base/oprdat.f90 keeps the legacy
! external procedure.
module OPRDAT_MOD
  use VARCFG_MOD, only: CFG_LMETRICVAR
  implicit none
  private
  public :: OPRDAT

contains

  subroutine OPRDAT (JEXOPT,KODE)
    use MCNVRT_MOD, only: MCNVRT
    use OPADD_MOD, only: OPADD, OPINCR
    use METRIC_MOD, only: N_METRIC_PRMS
    use OPCOM_MOD, only: WKSTR1
    use PLOT_MOD, only: NPLT
    use CONTRL_MOD, only: ICYC, NCYC, IY
    implicit none

    !     READS A FILE OF "MORE ACTIVITIES" AND SCHEDULES THEM FOR
    !     THE CURRENT STAND.

    !     N.L. CROOKSTON--FORESTRY SCIENCES LAB, MOSCOW, ID--FEB 2004

    !     JEXOPT = THE DATA SET REFERENCE NUMBER FOR READING THE FILE
    !              (NOTE THAT THE FILE MUST ALREADY BE OPENED).
    !     KODE   = IF POSITIVE, THE NUMBER OF ACTIVITIES ADDED
    !              IF NEGATIVE, THE NUMBER OF FAILURES TO ADD ACTIVITIES

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: MXADDP,IPASS,NADD,I,NPRMS,IACTK,IDT,KODE,JEXOPT,NFAIL
    integer :: MXREAD
    parameter (MXADDP = N_METRIC_PRMS)
    real    :: PRMS(MXADDP)
    real    :: CPRMS(MXADDP)

    !     IMPERIAL VARIANTS READ AT MOST 10 PARAMETERS PER ACTIVITY; METRIC
    !     VARIANTS READ UP TO N_METRIC_PRMS SO THEY CAN BE UNIT-CONVERTED.

    if (CFG_LMETRICVAR) then
       MXREAD = MXADDP
    else
       MXREAD = 10
    end if

    KODE = -999
    if (JEXOPT.le.0) return

    !     PICK UP READING WHERE EVER THE FILE POINTER IS AT THE TIME...

    IPASS = 0
    NADD = 0
    NFAIL = 0
    10 continue
    read (JEXOPT,'(A)',end = 30) WKSTR1
    if (TRIM(WKSTR1).eq.TRIM(NPLT)) then
       15 continue
       read (JEXOPT,'(A)',end = 30) WKSTR1
       if (WKSTR1(1:3).ne.'End') then
          read (WKSTR1,*) IACTK,IDT,NPRMS,(PRMS(I),I = 1, &
               & MIN(NPRMS,MXREAD))
          if (IDT.ge.IY(ICYC)) then
             if (CFG_LMETRICVAR) then
                call MCNVRT(IACTK,1,PRMS,CPRMS)
                do I = 1,NPRMS
                   PRMS(I) = PRMS(I) * CPRMS(I)
                end do
             end if
             call OPADD (IDT,IACTK,0,NPRMS,PRMS,KODE)
             if (KODE .eq. 0) then
                NADD = NADD+1
             else
                NFAIL = NFAIL+1
             end if
          end if
          goto 15
       end if
       if (NADD.gt.0) call OPINCR (IY,ICYC,NCYC)
       if (NFAIL .eq. 0) then
          KODE = NADD
       else
          KODE = -NFAIL
       end if
       return
    else
       20 continue
       read (JEXOPT,'(A)',end = 30) WKSTR1
       if (WKSTR1(1:3).ne.'End') goto 20
       goto 10
    end if
    30 continue

    rewind JEXOPT

    !     IF ONLY ON THE FIRST PASS THROUGH THE DATA, TRY AGAIN.

    if (IPASS.eq.1) return
    IPASS = 1
    goto 10
  end subroutine OPRDAT

end module OPRDAT_MOD
