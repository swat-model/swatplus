      subroutine plant_parm_read

      !! plants.plt: 58 columns (1-53, avg/ab/bg lignin, class, description); class is also pl_class.
      !! with codes.bsn event /= 0 (NAM), older 55-column NAM files (no lignin columns) get 0.12 lignin

      use input_file_module
      use maximum_data_module
      use plant_data_module
      use basin_module
      use utils, only : split_line

      implicit none

      external :: search
      integer :: ic = 0                   !none       |plant counter
      character (len=80) :: titldum = ""  !           |title of file
      character (len=80) :: header = ""   !           |header of file
      integer :: eof = 0              !           |end of file
      integer :: imax = 0             !none       |determine max number for array (imax) and total number in file
      integer :: mpl = 0              !           |
      logical :: i_exist              !none       |check to determine if file exists
      character (len=2500) :: line = ""       !   |one plant line
      character (len=50) :: fields(100) = ""  !   |columns of one plant line (older NAM layout)
      integer :: nf = 0               !none       |number of columns in the plant line
      integer :: k = 0                !none       |column counter
      integer :: ios = 0              !none       |read status of the plant line


      eof = 0
      imax = 0
      mpl = 0

      inquire (file=in_parmdb%plants_plt, exist=i_exist)
      if (.not. i_exist .or. in_parmdb%plants_plt == " null") then
        allocate (pldb(0:0))
        allocate (plcp(0:0))
        allocate (pl_class(0:0))
        if (bsn_cc%cswat == 2) allocate (res_part_fracs(0:0))
      else
      do
        open (104,file=in_parmdb%plants_plt)
        read (104,*,iostat=eof) titldum
        if (eof < 0) exit
        read (104,*,iostat=eof) header
        if (eof < 0) exit
          do while (eof == 0)
            read (104,*,iostat=eof) titldum
            if (eof < 0) exit
            imax = imax + 1
          end do
        allocate (pldb(0:imax))
        allocate (plcp(0:imax))
        allocate (pl_class(0:imax))
        if (bsn_cc%cswat == 2) allocate (res_part_fracs(0:imax))

        rewind (104)
        read (104,*,iostat=eof) titldum
        if (eof < 0) exit
        read (104,*,iostat=eof) header
        if (eof < 0) exit

        do ic = 1, imax
          !! read the whole plant line as text first, then read pldb from that text.
          !! reading pldb straight from the file would let a short line continue onto the
          !! line of the next plant and shift every plant after it; reading from the text makes
          !! a short line a read error (ios /= 0) instead
          read (104,'(a)',iostat=eof) line
          if (eof < 0) exit
          !! remove the carriage return left at the end of the line by Windows (CRLF) files
          if (index(line, achar(13)) > 0) line(index(line, achar(13)):) = " "

          !! 58-column layout: 1-53, avg/ab/bg lignin (54-56, into pldb%lig), class, description
          read (line,*,iostat=ios) pldb(ic)

          !! the read failed and this is a NAM dataset (codes.bsn event /= 0) - try the older
          !! 55-column NAM layout: 1-53, class, description, with no lignin columns
          if (ios /= 0 .and. bsn_cc%nam1 /= 0) then
            call split_line (line, fields, nf)
            if (nf == 55) then
              !! rebuild the line with the default lignin fractions (0.12) after column 53,
              !! so it has 58 columns and can be read the same way
              line = ""
              do k = 1, nf
                line = trim(line) // " " // trim(fields(k))
                if (k == 53) line = trim(line) // " 0.12 0.12 0.12"
              end do
              read (line,*,iostat=ios) pldb(ic)
              !! in the older layout columns 28, 50, 52, 53 held usle_c_min, frac_sw_gro,
              !! rsd_pctcov, rsd_covfac - different parameters - so use the plant_db defaults
              pldb(ic)%lmf_mat = 0.03
              pldb(ic)%rt_depco = 0.2
              pldb(ic)%ero_rsdfac = 0.75
              pldb(ic)%ero_biofac = 0.2
            end if
          end if

          !! still not read - wrong number of columns, text where a number goes, or a decimal
          !! in an integer column (110.00000 in days_mat) - stop instead of running on the
          !! default values left in pldb from the failing column on
          if (ios /= 0) then
            write (9001,*) "ERROR: plants.plt plant ", trim(pldb(ic)%plantnm), " could not be read - 58 columns expected, days_mat and yrs_mat as whole numbers"
            error stop "plants.plt could not be read - 58 columns expected, see diagnostics.out"
          end if

          !! the class column (row_crop, forest, ...) is also the plant class used by the
          !! calibration conditions (pl_class) - the original NAM read took it from the same column
          pl_class(ic) = pldb(ic)%vclass
          !! years to maturity is at least 1
          pldb(ic)%mat_yrs = Max (1, pldb(ic)%mat_yrs)

          !! carbon model on - residue partition fractions from the lignin columns
          !! (above and below ground; avg_lig_frac is not used): structural = lignin / 0.8,
          !! metabolic = the rest. with carbon off the lignin columns are read but not used
          if (bsn_cc%cswat == 2) then
            res_part_fracs(ic)%lig_frac_abg = pldb(ic)%lig%lig_frac_abg
            res_part_fracs(ic)%lig_frac_blg = pldb(ic)%lig%lig_frac_blg
            res_part_fracs(ic)%str_frac_abg = res_part_fracs(ic)%lig_frac_abg / .80
            res_part_fracs(ic)%str_frac_blg = res_part_fracs(ic)%lig_frac_blg / .80
            res_part_fracs(ic)%meta_frac_abg = 1.0 - res_part_fracs(ic)%str_frac_abg
            res_part_fracs(ic)%meta_frac_blg = 1.0 - res_part_fracs(ic)%str_frac_blg
          endif
        end do

        exit
      enddo
      endif

      db_mx%plantparm = imax

      close (104)
      return

      end subroutine plant_parm_read
