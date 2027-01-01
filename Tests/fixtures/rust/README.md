# Mathematica and Rust cross-checks

The standalone Cargo crate in this directory generates exact reference values
using the Rust workspace at revision `b98d3338246a3e3d9c13ef1585700f302da110eb`.
The Wolfram tests compute their answers independently. They never invoke Cargo.

## Regeneration

The generator writes beside its own manifest. From the package root, make a
scratch copy of the generator and compare the results with the checked-in
files. The manifest uses local dependencies under `/workspace/rust`.
If the Rust checkout is elsewhere, adjust the paths in the scratch manifest.

```bash
set -e
fixtures=Tests/fixtures/rust
scratch=$(mktemp -d)
mkdir "$scratch/src"
cp "$fixtures"/Cargo.toml "$fixtures"/Cargo.lock "$scratch/"
cp "$fixtures"/src/main.rs "$scratch/src/"
CARGO_TARGET_DIR=/cargo-target/ai-projects \
  nice -n 10 cargo run --locked --manifest-path "$scratch/Cargo.toml"
for file in "$fixtures"/*.json; do
  cmp "$file" "$scratch/${file##*/}"
done
```

Check any differences before copying individual files back. Run the focused
tests first. The last line should read `RESULT` followed by a positive test
count and zero failures. Then run the complete suite.

```bash
wolframscript -file Tests/RunTestFile.wls Tests/CrossCheck.wlt 120
wolframscript -file Tests/RunTests.wls
```

## Conventions and coverage

All JSON files have a top-level `family`, `rust_function`, `convention`, and
family-specific records. Partition and composition vectors are written in the
Rust library's displayed order. Polynomial coefficient vectors are ascending
degree order. Rational coefficients are JSON integers when integral and strings
such as `"1/2"` otherwise. Symmetric-function terms are `[index, coefficient]`;
q-polynomial terms use `[index, [c_0,c_1,...]]`; multivariate terms use
`[exponent_vector, coefficient]`.

The original 19 fixtures cover the following families.

- Kostka numbers through degree 7, selected Littlewood--Richardson products
  of total degree at most 8, and symmetric-group characters through degree 7;
- all classical transition matrices between `m`, `e`, `h`, `p`, and `s`
  through degree 6;
- modified-Macdonald `B_mu` and `nabla` eigenvalues through degree 4;
- all Rust-valid area sequences of sizes 1--4 for unicellular LLT, including
  raw, Schur, and `q -> q+1` elementary data, plus their chromatic functions;
- fundamental-to-monomial quasisymmetric conversions through degree 4 and a
  product;
- small key, atom, and Schubert polynomials;
- Eulerian polynomials and exact real-rootedness/interlacing decisions;
- Lah and Petrie symmetric functions;
- partitions, compositions, set partitions, and their enumeration/refinement
  data;
- permutation statistics, cycle types, Foata maps, and classical pattern
  avoidance counts;
- graph independence, matching, and chromatic polynomials;
- poset linear-extension counts, order-polynomial values, and P-Eulerian
  polynomials;
- basis-list matroid operations, Tutte polynomials, and independent sets;
- lattice-path matroid bases from Dyck area sequences; and
- Schur plethysms.

## Basis conversions

The following three files use one line per record. The consumer checks the
full input set, the record fields and the individual terms. It reports the
input indices for incorrect expansions.

* `hall-macdonald.json` covers the 29 partitions in degrees 1 through 6.
  The Schur expansion of ordinary Hall–Littlewood $P$ has terms
  `[partition, t_degree, coefficient]`. For modified Macdonald
  $\widetilde H$ each term is `[partition, q_degree, t_degree, coefficient]`.
  Rust stores the outer polynomial in $t$, so the generator writes the
  inner exponent first. In degree two,
  $P_2=s_2-ts_{11}$, $P_{11}=s_{11}$,
  $\widetilde H_2=s_2+qs_{11}$ and $\widetilde H_{11}=s_2+ts_{11}$.
* `power-sums.json` covers all 127 compositions in degrees 1 through 7.
  Type 1 is `psi_to_monomial` and `PowerSumQSymmetric`. Type 2 is
  `phi_to_monomial` and `PowerSumAltQSymmetric`. Each term is an ordered
  composition and an exact rational coefficient of the monomial
  quasisymmetric function.
* `transitions-421.json` gives all 25 ordered basis pairs from
  `m,e,h,p,s` for each of $(4,2,1)$ and its conjugate $(3,2,1,1)$.
  A record is the row indexed by the input partition in the transition
  matrix from the source basis to the target basis. Missing terms have
  coefficient zero.

## Insertion and evacuation

In `tableaux.json`, each nonempty binary $3\times3$ matrix is encoded by
an integer from 1 to 511. Bit $3i+j$ selects the pair $(i+1,j+1)$ for
$0\le i,j<3$. The least significant bit selects $(1,1)$. List the pairs
lexicographically to obtain a biword $(u,v)$ with both rows allowed to
have repeated letters. The outputs are the insertion and recording
tableaux, in that order, with rows listed from the top.

For ordinary RSK, compare `Tableau::biword_rsk` with both call forms of
`BiwordRSK`. For dual RSK, reverse both words and replace each top letter
$a$ by $4-a$. This orders ties in the top row by decreasing bottom
letter. If the ordinary outputs are $(P,Q)$, the expected dual outputs
are $(P^\mathsf{T},\operatorname{evac}_3(Q)^\mathsf{T})$. Evacuation
uses the alphabet size 3 even when the last row of the matrix is empty.
Rust computes these outputs by Bender–Knuth involutions and transposition.
Wolfram Language inserts the transformed biword using both call forms of
`BiwordRSKDual`.

The `evacuation` array checks all three standard tableaux of shape
$(3,1)$. Ordinary evacuation followed by dual evacuation equals four
promotions. Reversing the two operations gives a different result on
each input.
