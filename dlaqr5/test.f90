program test_dlaqr5
  implicit none
  integer, parameter :: n = 6, nsh = 2
  integer :: i, j
  logical :: wantt, wantz
  integer :: kacc22, ktop, kbot, ldh, ldz, ldv, ldu, ldwv, ldwh
  integer :: iloz, ihiz, nv, nh
  double precision :: h(n, n), z(n, n), sr(nsh), si(nsh)
  double precision :: v(3, nsh), u(3*nsh, nsh), wv(n, 2*nsh), wh(2*nsh, n)

  ! Setup
  wantt = .true.
  wantz = .true.
  kacc22 = 0          ! first test: no U accumulation
  ktop = 2            ! Use window 2:5 in H
  kbot = 5
  ldh = n
  ldz = n
  ldv = 3
  ldu = 3*nsh
  ldwv = n
  ldwh = 2*nsh
  iloz = 1
  ihiz = n
  nv = 3              ! < (kbot-ktop+1)
  nh = 3

  ! Upper Hessenberg H
  h = 0.0d0
  do i=1,n
    h(i,i) = 2.0d0 + i
    if(i < n) h(i+1,i) = 1.0d0 + i/10.0d0
    if(i < n) h(i,i+1) = -1.0d0 - i/10.0d0
  end do

  ! Identity Z
  z = 0.0d0
  do i = 1, n
    z(i,i) = 1.0d0
  end do

  ! Shifts not exactly eigenvalues!
  sr(1) = h(3,3) + 0.25d0
  si(1) = 0.0d0
  sr(2) = h(4,4) - 0.33d0
  si(2) = 0.0d0

  v = 0.0d0; u = 0.0d0; wv = 0.0d0; wh = 0.0d0

  print *, 'IN: H'
  call printmat(h,n,n)
  print *, 'IN: Z'
  call printmat(z,n,n)
  print *, 'IN: Shifts:', sr
  print *, 'IN: ShiftI:', si

  call dlaqr5(wantt, wantz, kacc22, n, ktop, kbot, nsh, sr, si, &
              h, ldh, iloz, ihiz, z, ldz, v, ldv, u, ldu, nv, wv, ldwv, nh, wh, ldwh)

  print *, 'OUT: H'
  call printmat(h,n,n)
  print *, 'OUT: Z'
  call printmat(z,n,n)

contains
  subroutine printmat(a, nr, nc)
    implicit none
    integer, intent(in) :: nr, nc
    double precision, intent(in) :: a(nr, nc)
    integer :: i, j
    do i = 1, nr
      write(*,'(100f8.3)') (a(i,j), j=1, nc)
    end do
  end subroutine printmat


end program test_dlaqr5
