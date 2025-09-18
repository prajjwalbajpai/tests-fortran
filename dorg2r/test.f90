program dorg2r_klt_n
  implicit none
  integer, parameter :: m = 7, n = 7, k = 3, lda = 7, lwork = 7
  integer :: info, i, j
  double precision :: a(lda, n), tau(k), work(lwork)

  external dorg2r

  ! Initialize a (left k columns with "reflectors", rest junk)
  a = 0.0d0
  do i = 1, m
     do j = 1, n
        if (j <= k) then
           if (i == j) then
              a(i,j) = 2.0d0  ! example: "reflector" structure
           else if (i > j) then
              a(i,j) = 0.1d0 * i + 0.01d0 * j  ! arbitrary value
           end if
        end if
     end do
  end do

  ! Set tau
  do i = 1, k
     tau(i) = 1.0d0  ! for illustration; in real QR, this comes from factorization
  end do

  ! Print input matrix (row-major order)
  print *, "Input matrix A (row by row):"
  do i = 1, m
     do j = 1, n
        write(*,'(F30.25)', advance='no') a(i, j)
     end do
     write(*,*)
  end do

  ! Print tau
  print *, "Tau vector:"
  do i = 1, k
     write(*,'(F30.25)', advance='no') tau(i)
  end do
  write(*,*)

  ! Print work vector before dorg2r
  print *, "Work vector before dorg2r:"
  do i = 1, lwork
     write(*,'(F30.25)', advance='no') work(i)
  end do
  write(*,*)

  ! Call dorg2r: form Q from reflectors in a and tau
  call dorg2r(m, n, k, a, lda, tau, work, info)
  if (info /= 0) then
    print *, "Error in dorg2r: info = ", info
    stop
  end if

  ! Print output matrix Q (row-major order)
  print *, "Output matrix Q (orthonormal columns; row by row):"
  do i = 1, m
     do j = 1, n
        write(*,'(F30.25)', advance='no') a(i, j)
     end do
     write(*,*)
  end do

end program dorg2r_klt_n
