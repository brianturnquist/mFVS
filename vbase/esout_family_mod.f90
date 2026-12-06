!==================================!
!   Copy establishment print data   !
!==================================!
! ESTB writes a blank record without an output item. STRP writes the
! leading blank of the input record. The two models also use different
! retry delays when deleting the temporary establishment output file.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   ESOUT_ESTB  estb/esout.f  AK, CI, EM, IE, KT
!   ESOUT_STRP  strp/esout.f  BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS
module ESOUT_FAMILY_MOD
  implicit none
  private
  public :: ESOUT_FAMILY

  integer, parameter :: ESOUT_RETRY_DELAY_ESTB = 100, ESOUT_RETRY_DELAY_STRP = 1

contains

  subroutine ESOUT_FAMILY (LFG)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: LFG

    select case (CFG_VARIANTCD)
    case ('AK','CI','EM','IE','KT')
      call COPY_ESTABLISHMENT_REPORT(OMIT_BLANK_ITEM=.true., RETRY_DELAY=ESOUT_RETRY_DELAY_ESTB)
    case ('BC','BM','CA','CR','CS','EC','LS','NC','NE','OC','ON','OP','PN','SN','SO','TT','UT','WC','WS')
      call COPY_ESTABLISHMENT_REPORT(OMIT_BLANK_ITEM=.false., RETRY_DELAY=ESOUT_RETRY_DELAY_STRP)
    case default
      call DISPATCH_UNBOUND('ESOUT_FAMILY')
    end select

  contains

    subroutine COPY_ESTABLISHMENT_REPORT(OMIT_BLANK_ITEM, RETRY_DELAY)
      use ISTLNB_MOD, only: ISTLNB
      use ESHAP_MOD, only: IPRINT, JOREGT
      use CONTRL_MOD, only: JOSTND
      implicit none

      !     PART OF THE ESTABLISHMENT MODEL SUBSYSTEM.  COPIES THE
      !     PRINT DATA FROM FILE JOREGT TO JOSTND. CALLED FROM MAIN.

      ! Common blocks
      include 'PRGPRM.f90'

      ! Variables
      integer :: ISTAT,ICOUNT
      character(len=132) :: RECORD
      logical, intent(in) :: OMIT_BLANK_ITEM
      integer, intent(in) :: RETRY_DELAY
      logical :: LL

      !     IF NO OUTPUT IS ASKED FOR (IPRINT = 0), DO NOT OPEN THE FILE.

      if (IPRINT.eq.0.or. JOREGT.eq.JOSTND) return

      !     IS FILE OPENED?

      inquire(UNIT = JOREGT,OPENED = LL)
      if (.not.LL) return

      !     REWIND THE ESTAB OUTPUT FILE.

      ENDFILE JOREGT
      rewind JOREGT

      !     COPY THE FILE TO THE PRINTER.

      10 continue
      read (JOREGT,20,end = 40) RECORD
      20 format (A)
      if (.not.LFG) then
         LFG = .true.
         write (JOSTND,30)
         30 format (132('-'))
      end if

      if (RECORD.ne.' ' .or. .not.OMIT_BLANK_ITEM) then
         write (JOSTND,20) RECORD(1:MAX0(1,ISTLNB(RECORD)))
      else
         write (JOSTND,20)
      end if
      goto 10
      40 continue

      !     PREPARE THE FILE FOR THE NEXT STAND.

      !      REWIND JOREGT
      close (JOREGT, STATUS = "DELETE",IOSTAT = ISTAT)
      ICOUNT = 0
      do while (ISTAT /= 0)
         ICOUNT = ICOUNT + 1
         call SLEEP(RETRY_DELAY)
         close (JOREGT, STATUS = "DELETE",IOSTAT = ISTAT)
         if (ICOUNT .ge.5) then
            write(*,*) 'ATTEMPT TO CLOSE FILE AT ESOUT LINE 60 FAILED'
            exit
         end if
      end do
      return
    end subroutine COPY_ESTABLISHMENT_REPORT

  end subroutine ESOUT_FAMILY

end module ESOUT_FAMILY_MOD
