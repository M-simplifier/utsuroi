# A moving section of the 120-cell

The 600 vertices of the regular 120-cell lie on a unit sphere in four dimensions. Give each vertex a small ball. As a three-dimensional slice passes through each ball, a dot appears, grows and recedes. The vertices keep their IDs even while invisible.

~~~haskell
import Utsuroi (V3)
import Utsuroi.Polytope

cloud :: Double -> [(Int, V3, Double)]
cloud t =
  [ (i, xyz, 0.12 * size)
  | Section i xyz _ size <- slice120 (Spin t (t/3) (2*t) 0) 4 0 0.18 ]

main :: IO ()
main = print (take 3 (cloud 1))
~~~

The four angles are in radians, applied in the XW, YZ, ZW and XY planes, in that order. Positive angles turn the first axis towards the second. The three numbers after the spin set spatial scale, slice centre and half-width. Scale changes XYZ only. A zero scale collapses all visible centres to the origin.

For a rotated vertex (x,y,z,w), set u = (w − centre) / half-width. If |u| < 1, the visible radius fraction is √(1 − u²). At either boundary the dot vanishes. The host chooses its maximum drawn radius and its physical radius. This construction slices vertex balls. It does not generate the faces of a solid polyhedron.

## Follow one dot or step a whole cloud

- `vertex120 spin4 i` gives the rotated unit XYZ and W at ID i, including hidden vertices. IDs run from 0 through 599.
- `foldSlice120 emit seed spin4 scale centre halfWidth` visits the same visible vertices as `slice120` in ascending order. The callback receives the accumulator, ID, scaled XYZ, W and size. This avoids building a list.
- `foldChords120 emit seed before after centre halfWidth` visits every ID whose linearly interpolated W intersects the open window. It supplies the accumulator, ID, then **unit XYZ and W at each original endpoint**. Attach the two translations and scales independently. This catches through-crossings that pairing two visible lists would lose.

For a step, clip the time parameter to the portion where |u| < 1. If W is constant and visible, use the entire step. Otherwise solve for the times when u reaches −1 and +1, sort them and intersect with [0,1]. Evaluate both the moving object and the dot on that same interval. A dot may reach its largest radius between samples. Taking just the larger endpoint radius can miss contact. For the linear model the maximum occurs at the clipped time closest to u = 0. That maximum can be used for a conservative broad phase. Subdivide for finer motion. The chord does not bound a curved rotation.

## Construction and limits

The unit 600-cell has 8 axial points, 16 signed half-cube points and 96 even permutations of signed golden-ratio coordinates. Join nearest neighbours. Each four-clique is a tetrahedron whose normalized centre gives a vertex of the dual 120-cell. The implementation builds this table once in lexicographic clique order. Each subsequent pass shares four sine/cosine pairs and scans 600 entries. Warm a pass before a latency-sensitive scene.

Non-finite inputs, non-positive half-widths and XYZ scales outside [0, 10¹⁰⁰] give an empty slice. Bad indices or invalid rotations yield `Nothing` in `vertex120`. Computation uses Double. The geometry is a Haskell API. Studio and the command-line score format still edit the four original forms.
