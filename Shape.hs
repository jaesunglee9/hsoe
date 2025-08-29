module Shape where

data Shape = Ellipse Radius Radius
           | Rectangle Side Side
	   | RtTriangle Side Side
           | Polygon [Vertex]
  deriving Show

type Side = Float
type Radius = Float
type Vertex = (Float, Float)


rtTriangle :: Side -> Side -> Shape
rtTriangle s1 s2 = Polygon[(0, 0), (s1, 0), (0, s2)]


rectangle :: Side -> Side -> Shape
rectangle s1 s2 = Polygon[(0, 0), (s1, 0), (0, s2), (s1, s2)]


square :: Side -> Shape
square s = rectangle s s


circle :: Radius -> Shape
circle r = Ellipse r r


regularPolygon :: Int -> Side -> Shape
regularPolygon n s = Polygon vertices
  where
    ta = 2 * pi / fromIntegral n

    ns ((px, py), pa) =
      let
        na = pa + ta
	nv = (px + s * cos na, py + s * sin na)
      in
        (nv, na)

    is = ((0, 0), -ta)

    vertices = map fst (take n (iterate ns is))


area :: Shape -> Float
area (Rectangle s1 s2) = s1 * s2
area (RtTriangle s1 s2) = s1 * s2 / 2
area (Polygon(v1:v2:v3:vs))
    = triArea v1 v2 v3 + area(Polygon(v1:v3:vs))
ares (Polygon _)
    = 0

triArea :: Vertex -> Vertex -> Vertex -> Float
triArea v1 v2 v3 =
  let
    a = distBetween v1 v2
    b = distBetween v2 v3 
    c = distBetween v3 v1
    s = 0.5 * (a + b + c)
  in
    sqrt (s * (s - a) * (s - b) * (s - c))

distBetween :: Vertex -> Vertex -> Float
distBetween (x1, y1) (x2, y2) =
  sqrt((x1 - x2)^2 + (y1 - y2)^2)