      program RTOOLS
c
c  Source file P.FOR   Copyright (c) 2011-2014 by Clyde R. Shappee
c                           All Rights Reserved.
c
c
c  calculates 1% parallel reistor combinations.
c
c     Revised 2000-03-03 to check if desired resistor is already a 1%
c                        value.
c     Revised 2000-08-05 to report the nearest 1% value to desired
c                        value
c     Revised 2011-09-03 Added compose any value feature.  Corrected 
c                        output formatting so values are displayed without
c                        decimal point and percentage error is displayed
c                        in engineering notation
c     Revised 2014-12-25 Fixed I/O problem with values less than 100
c

      

      dimension stdval (96)
      dimension values (577)
      data stdval /10.0, 10.2, 10.5, 10.7, 11.0, 11.3, 11.5, 11.8, 12.1,
     .             12.4, 12.7, 13.0, 13.3, 13.7, 14.0, 14.3, 14.7, 15.0,
     .             15.4, 15.8, 16.2, 16.5, 16.9, 17.4, 17.8, 18.2, 18.7,
     .             19.1, 19.6, 20.0, 20.5, 21.0, 21.5, 22.1, 22.6, 23.2,
     .             23.7, 24.3, 24.9, 25.5, 26.1, 26.7, 27.4, 28.0, 28.7,
     .             29.4, 30.1, 30.9, 31.6, 32.4, 33.2, 34.0, 34.8, 35.7,
     .             36.5, 37.4, 38.3, 39.2, 40.2, 41.2, 42.2, 43.2, 44.2,
     .             45.3, 46.4, 47.5, 48.7, 49.9, 51.1, 52.3, 53.6, 54.9,
     .             56.2, 57.6, 59.0, 60.4, 61.9, 63.4, 64.9, 66.5, 68.1,
     .             69.8, 71.5, 73.2, 75.0, 76.8, 78.7, 80.6, 82.5, 84.5,
     .             86.6, 88.7, 90.9, 93.1, 95.3, 97.6/

c
c maxval is the total number of resistors in the table
c
      maxval = 577
c
c set up six decades of data
c
      do 100 i = 1,96
      values      (i) = stdval(i)
      values   (i+96) = stdval (i) * 10.0
      values (i+2*96) = stdval (i) * 100.0
      values (i+3*96) = stdval (i) * 1000.0
      values (i+4*96) = stdval (i) * 10000.0
      values (i+5*96) = stdval (i) * 100000.0
 100  continue
      values (maxval) = 10.0E6

C     write (*,*) values (maxval)


c
c  Resistor table has been initialized now figure out what the user wants to do
c
 200  error = 1.0e10

      write (*, 210)
 210  format (///,1x, 'Resistor Utility Rev. 2021-06-06',//
     .            1x, '1 = Divider Tool',/
     .            1x, '2 = Make a // combination with given resistor',/
     .            1x, '3 = Make any given resistor value',/
     .            1x, '0 = Quit',/
     .            1x, 'Selection? '\)
      read (*,*) isel

      if (isel .eq. 1) go to 1000
      if (isel .eq. 2) go to 2000
      if (isel .eq. 3) go to 3000
      
      if (isel .eq. 0) go to 9000       
      go to 200

 1000 write  (*, 1010)
 1010 format (//,1x, 'Enter Vtop '\)
      read (*,*) vtop

      write  (*, 1020)
 1020 format (/,1x,  'Enter Vout '\)
      read (*,*) vout

      write  (*, 1030)
 1030 format (/,1x,  'Enter Vbot '\)
      read (*, *) vbot

      voltage = vtop - vbot

c
c find the desired ratio
c
      
      do 1050 i = 1,577

      do 1040 j = 1, 577
     
      
      current = voltage /(values (i) + values (j))
      v =  vtop-current * values (j) 
      
c
c test to see if we have found a better value
c
      if (abs (v - vout) .ge. error) go to 1040
      m = i
      n = j
      error = abs (v - vout)
      

1040  continue
1050  continue

c write the terminal values of i and j to show we searched the whole list
c      write (*, *) i, j

      write (*, 1060)
 1060 format (//,1x, 'Top Resistor:    '\) 
      call displayr (values (n))
      write (*, 1065)
 1065 format (   1x, 'Bottom Resistor: '\) 
      call displayr (values (m))
c
c now do the error computation
c
      current = voltage / (values (m) + values (n))
c     write (*, *) current
      vact = current * values (m) + vbot
      error = (vout-vact)/v * 100
      write (*, 1070) vact, error
 1070 format (//,1x, 'Actual Voltage: ', F15.3,
     .           4x, 'Percentage error: ', f7.4)
      
      go to 200

 2000 continue
c
c parallel combination with given resistor
c
      write (*, 2010)
2010  format (/,1x, '  Enter the given value '\)
      read (*,*) given

      write (*, 2030)
2030  format (1x,   'Enter the desired value '\)
      read (*, *) dv
c
c check for desired value in the standard list
c
      do 2050 i = 1,maxval
      if (dv .eq. values (i)) goto 2060
 2050 continue
      goto 2075

 2060 write (*, 2070) 
 2070 format (//,1x, 'Exact value found in 1% standard values!',//,
     .1x, 'Resistor value: ')
      call displayr (values (i))
      call twoblanklines
      
      goto 200



c
c find the desired parallel resitor
c
 2075 continue
  
  
      do 2190 j = 1, maxval
  
      v = (values (j) * given) / (values (j) + given)
 
  
c
c calculate the absolute error in percent
c
      t = (dv - v) / dv
      t = abs (t) * 100.0
  
c      write (*, 170)  j, v, t
c 170  format (1x, i3, 1x, 1pg12.5, 1x 1pg12.5)
  
      if (t .ge. error) go to 2190
c
c a new minimum has been found, so mark the spot
c
      m = j
      error = t
      if (error .ne. 0) go to 2190

      write (*, 2180) 
 2180 format (//1x,'Exact solution found!  '\)
      call twoblanklines
      write (*, 2182)
 2182 format ('Given Resistor    '\)
      call displayr (given)
      call newline
      write (*, 2184)
 2184     format ('Parallel Resistor ')
      call displayr (values (m))
 

  
 2190 continue
  
      if (error .ge. 100.0) go to 2300
  
      write (*, 2210) error
 2210 format (//,1x,'Solution found,  Error: ',  F10.1,'%')
      call twoblanklines
      write (*, 2280)
 2280 format ('       Given Resistor: '\)
      call displayr (given)
      write (*, 2285)
 2285 format ('     Parallel Resitor: '\)
      call displayr (values (m)) 
  
 2290 go to 200
  
  
 2300 write (*, 2310)
 2310 format (//,1x,'No solution found.  Error > 100% ')

      go to 2290

 2320 write (*, 2321) stdval (maxval)
 2321 format (//,1x,'Given value out of range 10 to', 
     .               F10.1, ' Ohms.',//)
       
      go to 200

 3000 continue
c
c make any resistor value
c
      write (*, 3030)
3030  format (1x, 'Enter the desired value  '\)
      read (*, *) dv
c
c check for desired value in the standard list
c


c need to fix the test for equality....
c    should not be a test for equal
c
      do 3050 i = 1,maxval
      if (dv .eq. values (i)) goto 3060
 3050 continue
      goto 3075

 3060 write (*, 3070) 
 3070 format (//,1x, 'Exact value found in 1% standard values!')
      call twoblanklines
      call displayr (values (i))
      goto 200
c
c first do the series case
c
3075  do 3190 i=1,maxval
      do 3185 j=1,maxval
   
      v = values (i) + values (j)
c
c calculate the absolute error in percent
c
      t = (dv - v) / dv
      t = abs (t) * 100.0

      if (t .ge. error) go to 3185
c
c a new minimum has been found, so mark the spot
c
      m = j
      n = i
      error = t
      if (error .ne. 0.0) go to 3185
c
c the error was zero, so print out the values found
c
      write (*, 3180) 
 3180 format (//1x,'Exact series solution found!  ')
      call twoblanklines
      call tworesistors (values (n), values (m))
      go to 3290
  
 3185 continue
 3190 continue
  
      if (error .ge. 100.0) go to 3300
  
      write (*, 3110) error
 3110 format (//,1x,'Series solution found,    Error: ',F10.1,'%')
      call twoblanklines
      call tworesistors (values (n), values (m))
  
 3290 go to 4075

 3300 write (*, 3310)
 3310 format (//,1x,'No solution found.  Error > 100% ')







c
c now do the parallel case
c
4075  error = 1.0e10
      do 4190 i=1,maxval
      do 4185 j=1,maxval
   
      v = 1.0 / (1.0 /values (i) + 1.0/values (j))
c
c calculate the absolute error in percent
c
      t = (dv - v) / dv
      t = abs (t) * 100.0

      if (t .ge. error) go to 4185
c
c a new minimum has been found, so mark the spot
c
      m = j
      n = i
      error = t
      if (error .ne. 0.0) go to 4185
c
c the error was zero, so print out the values found
c
      write (*, 4180)
 4180 format (//1x,'Exact parallel solution found!  ')
      call twoblanklines
      call tworesistors (values (n), values (m))   
      go to 4290
  
 4185 continue
 4190 continue
  
      if (error .ge. 100.0) go to 4300
  
      write (*, 4110) error 
 4110 format (//,1x,'Parallel solution found,  Error: ', 
     .                   F10.1,'%')
      call twoblanklines
      call tworesistors (values (n), values (m))

  
 4290  go to 200

 4300 write (*, 4310)
 4310 format (//,1x,'No solution found.  Error > 100% ')


 9000 stop
      end

      subroutine displayr (r)
      if (r .lt. 100.0) go to 20
      write (*, 10) int(r)
   10 format (I8)
      go to 40
   20 write (*, 30) r
   30 format (F8.1)
   40 continue    
      return
      end

      subroutine twoblanklines
      write (*, 1)
    1 format (1x,//)
      return
      end

      subroutine tworesistors (r1, r2)
c
c displays two resistor values on two consecutive lines
c
      i = 1
      write (*, 10) i
   10 format ('  Resistor ',I1, ': ')
      call displayr (r1)
      i = i + 1
      write (*, 10) i
      call displayr (r2)
      return
      end

      subroutine newline
      write (*, 1)
    1 format (1x,/)
      return
      end






