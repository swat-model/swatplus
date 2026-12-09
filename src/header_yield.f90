     subroutine header_yield
    
     use basin_module
     use hydrograph_module
     use output_path_module
     
     implicit none 
    
!!  yield biomass file
      if (pco%mgtout == "y") then
        call open_output_file(4700, "yield.out", 800)
        write (9000,*) "YLD                       yield.out"
        if (pco%csvout == "y") then
          call open_output_file(4701, "yield.csv", 800)
          write (9000,*) "YLD                       yield.csv"
        end if
      end if  
      
      
!!! BASIN CROP YIELDS
      if (sp_ob%hru == 0) return
      if (.not. pco%crop_bsn%already_read_in) then
        !! Without a basin_crop row, legacy CROPYLD y or b enables both basin yield files.
        if (pco%crop_yld == "y" .or. pco%crop_yld == "b") then
          pco%crop_bsn%y = "y"
          pco%crop_bsn%a = "y"
        end if
      end if
      if (pco%crop_bsn%y == "y") then
        call open_output_file(5100, "basin_crop_yld_yr.txt", 800)
        write (5100,*) bsn%name, prog
        write (5100,*) bsn_yld_hdr
        write (9000,*) "BASIN_CROP_YLD            basin_crop_yld_yr.txt"
      end if
      if (pco%crop_bsn%a == "y") then
        call open_output_file(5101, "basin_crop_yld_aa.txt", 800)
        write (5101,*) bsn%name, prog
        write (5101,*) bsn_yld_hdr
        write (9000,*) "BASIN_CROP_YLD            basin_crop_yld_aa.txt"
      end if
      if (pco%crop_bsn%m == "y") then
        call open_output_file(5102, "basin_crop_yld_mon.txt", 800)
        write (5102,*) bsn%name, prog
        write (5102,*) "     mon", bsn_yld_hdr
        write (9000,*) "BASIN_CROP_YLD            basin_crop_yld_mon.txt"
      end if
      if (pco%crop_bsn%d == "y") then
        call open_output_file(5103, "basin_crop_yld_day.txt", 800)
        write (5103,*) bsn%name, prog
        write (5103,*) "    jday     mon     day", bsn_yld_hdr
        write (9000,*) "BASIN_CROP_YLD            basin_crop_yld_day.txt"
      end if

      return
      end subroutine header_yield  