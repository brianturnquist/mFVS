!===================!
!   estb : esaddt   !
!===================!
! ESTB $Id$
! Checked home of ESADDT (SP09 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; estb/esaddt.f90 keeps the
! legacy external procedure.
module ESADDT_MOD
  implicit none
  private
  public :: ESADDT

contains

  subroutine ESADDT(ICALL)
    use MYOPEN_MOD, only: MYOPEN
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DBCHK_MOD, only: DBCHK
    use OPFIND_MOD, only: OPFIND, OPGET, OPGETC, OPDONE, OPDEL1
    use OPRDAT_MOD, only: OPRDAT
    use ARRAYS_MOD, only: DBH, ISP, PROB
    use PLOT_MOD, only: NPLT, IASPEC, ISLOP, KODTYP, ATBA, ELEV, GROSPC, OLDBA, SDIAC, SDIBC
    use CONTRL_MOD, only: VARACD, KWDFIL, ICYC, ITRN, JOSTND, IY
    implicit none

    !     ADD NEW TREES FROM A FILE OR EXTERNAL DATA BASE.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: ICALL

    logical :: DEBUG
    character(len=250) :: CMDLN
    character(len=250) :: FNAM
    character(len=4) :: CYR
    integer :: I,J,KODE,IKEEP,IPYR
    integer :: MYACT(1),NTODO,ITODO,NP,IACTK,IDT,KDT,IMETH
    integer :: FNO
    real    :: PRMS(2),SUM,SUMSP(8)
    integer :: IDANUW
    integer :: IDF

    !     KEEP THE FORMER ESTB/STRP SEEDLING BINS, INCLUDING THEIR KNOWN
    !     SPECIES-INDEX DEFECTS. A SCIENTIFIC CORRECTION IS A SEPARATE TASK.

    !     ADDTREES CODE = 432

    data MYACT/432/
    data FNO  /101/

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    !     IDF IS THE PSME SEEDLING BIN (SP04: A RUNTIME VALUE, NOT A PARAMETER).
    IDF = MERGE(5,3,CFG_VARIANTCD.eq.'AK'.or.CFG_VARIANTCD.eq.'CI'.or.&
         &CFG_VARIANTCD.eq.'EM'.or.CFG_VARIANTCD.eq.'IE'.or.CFG_VARIANTCD.eq.'KT')
    IDANUW = ICALL

    !     SET THE DEBUG OPTION

    call DBCHK (DEBUG,'ESADDT',6,ICYC)

    !     PROCESS ADDTREES KEYWORDS

    call OPFIND (1,MYACT,NTODO)
    if (DEBUG) write (JOSTND,5) NTODO
    5 format ('IN ESADDT: OPTS NTODO=',I2)
    if (NTODO .gt.0) then
       KDT = IY(ICYC+1)-1
       do ITODO = 1,NTODO
          ! An activity can have fewer than two parameters, and an error can
          ! come before the .es2 file is read. Its files are then deleted.
          PRMS = 0.0
          IKEEP = 0
          call OPGET(ITODO,2,IDT,IACTK,NP,PRMS)

          !         GET THE METHOD SWITCH

          IMETH = 1
          IPYR = INT(PRMS(1))+KDT ! planting year
          if (IABS(NP) .ge.2) IMETH = INT(PRMS(2))
          if (DEBUG) write (JOSTND,6) IMETH
          6 format ('IN ESADDT, IMETH=',I2)

          select case (IMETH)

             !           Run external program
          case (1)

             call OPGETC (ITODO,CMDLN)
             if (CMDLN .eq. ' ') goto 101

             !             The file name adds up to 40 characters to the keyword
             !             file's name. Refuse a request that does not fit.
             if (LEN_TRIM(KWDFIL)+40 .gt. LEN(FNAM)) goto 101

             !             Construct input filename: Keyfile_StandID_Year_BM.ES1
             J = 0
             do I = 1,250
                FNAM(I:I) = CHAR(32) ! put space code
                if (KWDFIL(I:I) .ne. ' ') then
                   J = J+1
                   FNAM(J:J) = KWDFIL(I:I)
                end if
             end do
             J = J+1
             FNAM(J:J) = '_'
             do I = 1,26
                if (NPLT(I:I) .ne. ' ') then
                   J = J+1
                   FNAM(J:J) = NPLT(I:I)
                end if
             end do
             J = J+1
             FNAM(J:J) = '_'
             write(CYR,'(I4)') KDT
             do I = 1,4
                if (CYR(I:I) .ne. ' ') then
                   J = J+1
                   FNAM(J:J) = CYR(I:I)
                end if
             end do
             J = J+1
             FNAM(J:J) = '_'
             do I = 1,2
                if (VARACD(I:I) .ne. ' ') then
                   J = J+1
                   FNAM(J:J) = VARACD(I:I)
                end if
             end do
             FNAM(J+1:J+5) = ".es1"

             !             open and populate file with information to send to
             !             external regeneration model: suffix = ".es1"

             call MYOPEN (FNO,FNAM(1:LEN_TRIM(FNAM)),&
                  &5,150,0,1,1,0,KODE)
             if (KODE .ne.0) goto 101

             ! concatenate the name of the exe and input fn
             if (LEN_TRIM(CMDLN)+1+LEN_TRIM(FNAM) .gt. LEN(CMDLN)) goto 101
             J = LEN_TRIM(CMDLN)+1
             CMDLN(J:J) = ' '
             do I = 1,LEN_TRIM(FNAM)
                if (FNAM(I:I) .ne. ' ' .and. J .le.250) then
                   J = J+1
                   CMDLN(J:J) = FNAM(I:I)
                end if
             end do

             ! StandID (1)
             write(FNO,'(A30)',ERR = 101) NPLT(1:LEN_TRIM(NPLT))
             ! Year (2)
             write(FNO,'(I30)',ERR = 101) IPYR
             ! ADDTREES fld2 (3)
             write(FNO,'(I30)',ERR = 101) INT(PRMS(1))

             !             Data requirements for Blue Mountains estab model
             write(FNO,'(I30)',  ERR = 101) KODTYP !hab code (4)
             write(FNO,'(I30)',  ERR = 101) ISLOP !slope    (5)
             write(FNO,'(I30)',  ERR = 101) IASPEC !aspect   (6)
             write(FNO,'(F30.1)',ERR = 101) ELEV*100. !elev     (7)
             write(FNO,'(F30.1)',ERR = 101) SDIBC/GROSPC !bsdi     (8)
             write(FNO,'(F30.1)',ERR = 101) SDIAC/GROSPC !asdi     (9)
             write(FNO,'(F30.1)',ERR = 101) OLDBA/GROSPC !ba       (10)
             write(FNO,'(F30.1)',ERR = 101) ATBA/GROSPC !aba      (11)
             SUM = 0.0
             do I = 1,8
                SUMSP = 0.0
             end do
             do I = 1,ITRN
                if (DBH(I) .gt.1.0) then
                   SUM = SUM + PROB(I)
                else
                   select case (ISP(I))
                   case (4) ! ABGR
                      SUMSP(1) = SUMSP(1) + PROB(I)
                   case (9) ! ABLA
                      SUMSP(2) = SUMSP(2) + PROB(I)
                   case (2) ! LAOC
                      SUMSP(3) = SUMSP(3) + PROB(I)
                   case (7) ! PICO
                      SUMSP(4) = SUMSP(4) + PROB(I)
                   case (1) ! PIMO
                      SUMSP(5) = SUMSP(5) + PROB(I)
                   case (8) ! PIEN
                      SUMSP(6) = SUMSP(6) + PROB(I)
                   case (10) ! PIPO
                      SUMSP(7) = SUMSP(7) + PROB(I)
                   case default ! PSME (IDF): FORMER ESTB = 5, FORMER STRP = 3
                      if (ISP(I).eq.IDF) SUMSP(8) = SUMSP(8) + PROB(I)
                   end select
                end if
             end do
             write(FNO,'(F30.1)',ERR = 101) SUM ! stand tpa >1" (12)
             ! spp tpa <1" (13-20)
             do I = 1,8
                write(FNO,'(F30.1)',ERR = 101) SUMSP(I)
             end do

             close(FNO)
             call SYSTEM(CMDLN)

             J = LEN_TRIM(FNAM)
             FNAM(J-3:J) = ".es2"
             call MYOPEN (FNO,FNAM(1:LEN_TRIM(FNAM)),&
                  &1,150,0,1,1,0,KODE)
             if (KODE .ne.0) goto 101
             read(FNO,'(I10)',ERR = 101,end = 101) IKEEP
             call OPRDAT(FNO,KODE)
             if (KODE .ge.0) then
                call OPDONE(ITODO,IDT)
                goto 202
             end if
             101 call OPDEL1(ITODO)
             202 if (IKEEP .ne.1) then
                close(FNO, STATUS = 'DELETE')
             else
                close(FNO, STATUS = 'KEEP')
             end if
          end select
       end do
    end if

    return
  end subroutine ESADDT

end module ESADDT_MOD
