function dgebal( job, N, A, strideA1, strideA2, offsetA, out, strideOut, offsetOut, scale, strideScale, offsetScale ) {
	// This implementation correctly handles:
	// 1. Zero-based indexing (vs Fortran's one-based indexing)
	// 2. Both row-major and column-major matrix layouts
	// 3. Flexible stride and offset parameters

	var canSwap;
	var noconv;
	var sfmin1;
	var sfmin2;
	var sfmax1;
	var sfmax2;
	var sclfac;
	var factor;
	var ica;
	var ira;
	var ca;
	var ra;
	var is;
	var c;
	var r;
	var k;
	var l;
	var i;
	var j;
	var g;
	var f;
	var s;

	sclfac = 2.0;
	factor = 0.95;

	// Quick return if possible
	if ( N === 0 ) {
		out[ offsetOut ] = 0.0; // ilo
		out[ offsetOut + strideOut ] = -1.0; // ihi (invalid)
		return 0;
	}

	if ( job === 'N' ) {
		is = offsetScale;
		for ( i = 0; i < N; i++ ) {
			scale[ is ] = 1.0;
			is += strideScale;
		}

		out[ offsetOut ] = 0.0; // ilo
		out[ offsetOut + strideOut ] = N - 1; // ihi
		return 0;
	}

	// Permutation to isolate eigenvalues if possible
	k = 0;
	l = N - 1;

	if ( job !== 'S' ) {
		// Row and column exchange
		noconv = true;
		while ( noconv ) {
			// Search for rows isolating an eigenvalue and push them down
			noconv = false;
			for ( i = l; i >= 0; i-- ) {
				canSwap = true;
				for ( j = 0; j <= l; j++ ) {
					if ( i !== j && A[ offsetA + (i*strideA1) + (j*strideA2) ] !== 0.0 ) {
						canSwap = false;
						break;
					}
				}

				if ( canSwap ) {
					scale[ offsetScale + (l*strideScale) ] = i; // Store the permutation
					if ( i !== l ) {
						// Swap row/column based on matrix storage format
						if ( isRowMajor( [ strideA1, strideA2 ] ) ) {
							// In row-major: swap l+1 elements of rows i and l
							dswap( l+1, A, strideA1, offsetA + (i*strideA2), A, strideA1, offsetA + (l*strideA2) );
							// Then swap N-k elements of columns i and l, starting from row k
							dswap( N-k, A, strideA2, offsetA + (i*strideA1) + (k*strideA2), A, strideA2, offsetA + (l*strideA1) + (k*strideA2) );
						} else {
							// In column-major: swap l+1 elements of columns i and l
							dswap( l+1, A, strideA2, offsetA + (i*strideA1), A, strideA2, offsetA + (l*strideA1) );
							// Then swap N-k elements of rows i and l, starting from column k
							dswap( N-k, A, strideA1, offsetA + (i*strideA2) + (k*strideA1), A, strideA1, offsetA + (l*strideA2) + (k*strideA1) );
						}
					}
					noconv = true;

					// Check if remaining submatrix is empty and return
					if ( l === 0.0 ) {
						out[ offsetOut ] = 0.0; // ilo
						out[ offsetOut + strideOut ] = 0.0; // ihi
						return 0;
					}
					l -= 1;
				}
			}
		}

		noconv = true;
		while ( noconv ) {
			// Search for columns isolating an eigenvalue and push them left
			noconv = false;
			for ( j = k; j <= l; j++ ) {
				canSwap = true;
				for ( i = k; i <= l; i++ ) {
					if ( i !== j && A[ offsetA + (i*strideA1) + (j*strideA2) ] !== 0.0 ) {
						canSwap = false;
						break;
					}
				}

				if ( canSwap ) {
					scale[ offsetScale + (k*strideScale) ] = j; // Store the permutation
					if ( j !== k ) {
						// Swap row/column based on matrix storage format
						if ( isRowMajor( [ strideA1, strideA2 ] ) ) {
							// In row-major: swap l+1 elements of rows j and k
							dswap( l+1, A, strideA1, offsetA + (j*strideA2), A, strideA1, offsetA + (k*strideA2) );
							// Then swap N-k elements of columns j and k, starting from row k
							dswap( N-k, A, strideA2, offsetA + (j*strideA1) + (k*strideA2), A, strideA2, offsetA + (k*strideA1) + (k*strideA2) );
						} else {
							// In column-major: swap l+1 elements of columns j and k
							dswap( l+1, A, strideA2, offsetA + (j*strideA1), A, strideA2, offsetA + (k*strideA1) );
							// Then swap N-k elements of rows j and k, starting from column k
							dswap( N-k, A, strideA1, offsetA + (j*strideA2) + (k*strideA1), A, strideA1, offsetA + (k*strideA2) + (k*strideA1) );
						}
					}
					noconv = true;
					k += 1;
				}
			}
		}
	}

	// Initialize `scale` for non-permuted submatrix
	is = offsetScale + (k*strideScale);
	for ( i = k; i <= l; i++ ) {
		scale[ is ] = 1.0;
		is += strideScale;
	}

	if ( job === 'P' ) {
		out[ offsetOut ] = k; // ilo
		out[ offsetOut + strideOut ] = l; // ihi
		return 0;
	}

	// Balance the submatrix in rows K to L, iterative loop for norm reduction (job = 'B')
	sfmin1 = dlamch( 'S' ) / dlamch( 'P' );
	sfmax1 = 1.0 / sfmin1;
	sfmin2 = sfmin1 * sclfac;
	sfmax2 = 1.0 / sfmin2;

	noconv = true;
	while ( noconv ) {
		noconv = false;
		for ( i = k; i <= l; i++ ) {
			// Compute column and row norms based on matrix storage format
			if ( isRowMajor( [ strideA1, strideA2 ] ) ) {
				// In row-major
				c = dnrm2( l-k+1, A, strideA1, offsetA + (k*strideA2) + (i*strideA1) );
				r = dnrm2( l-k+1, A, strideA2, offsetA + (i*strideA2) + (k*strideA1) );
				ica = idamax( l+1, A, strideA2, offsetA + (i*strideA1) );
				ca = abs( A[ offsetA + (i*strideA1) + (ica*strideA2) ] );
				ira = idamax( N-k, A, strideA1, offsetA + (i*strideA2) + (k*strideA1) );
				ra = abs( A[ offsetA + ((ira+k)*strideA2) + (i*strideA1) ] );
			} else {
				// In column-major
				c = dnrm2( l-k+1, A, strideA2, offsetA + (i*strideA1) + (k*strideA2) );
				r = dnrm2( l-k+1, A, strideA1, offsetA + (k*strideA1) + (i*strideA2) );
				ica = idamax( l+1, A, strideA1, offsetA + (i*strideA2) );
				ca = abs( A[ offsetA + (ica*strideA1) + (i*strideA2) ] );
				ira = idamax( N-k, A, strideA2, offsetA + (i*strideA1) + (k*strideA2) );
				ra = abs( A[ offsetA + (i*strideA1) + ((ira+k)*strideA2) ] );
			}

			if ( c === 0.0 || r === 0.0 ) {
				continue;
			}

			if ( isnan( c ) || isnan( r ) || isnan( ca ) || isnan( ra ) ) {
				return -3;
			}

			g = r / sclfac;
			f = 1.0;
			s = c + r;

			while ( c < g && max( f, c, ca ) < sfmax2 && min( r, g, ra ) > sfmin2 ) {
				f *= sclfac;
				c *= sclfac;
				ca *= sclfac;
				r /= sclfac;
				g /= sclfac;
				ra /= sclfac;
			}

			g = c / sclfac;

			while ( g >= r && max( r, ra ) < sfmax2 && min( f, c, g, ca ) > sfmin2 ) {
				f /= sclfac;
				c /= sclfac;
				g /= sclfac;
				ca /= sclfac;
				r *= sclfac;
				ra *= sclfac;
			}

			// Now balance
			if ( ( c + r ) >= factor * s ) {
				continue;
			}

			if ( f < 1.0 && scale[ offsetScale + (i*strideScale) ] < 1.0 ) {
				if ( f * scale[ offsetScale + (i*strideScale) ] <= sfmin1 ) {
					continue;
				}
			}

			if ( f > 1.0 && scale[ offsetScale + (i*strideScale) ] > 1.0 ) {
				if ( scale[ offsetScale + (i*strideScale) ] >= sfmax1 / f ) {
					continue;
				}
			}

			g = 1.0 / f;
			scale[ offsetScale + (i*strideScale) ] *= f;
			noconv = true;

			// Apply scaling factors based on matrix storage format
			if ( isRowMajor( [ strideA1, strideA2 ] ) ) {
				// In row-major
				dscal( N-k, g, A, strideA1, offsetA + (i*strideA2) + (k*strideA1) );
				dscal( l+1, f, A, strideA2, offsetA + (i*strideA1) );
			} else {
				// In column-major
				dscal( N-k, g, A, strideA2, offsetA + (i*strideA1) + (k*strideA2) );
				dscal( l+1, f, A, strideA1, offsetA + (i*strideA2) );
			}
		}
	}

	out[ offsetOut ] = k; // ilo
	out[ offsetOut + strideOut ] = l; // ihi
	return 0;
}