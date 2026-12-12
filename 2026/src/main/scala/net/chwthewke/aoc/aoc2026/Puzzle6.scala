package net.chwthewke.aoc
package aoc2026

import cats.data.Ior
import cats.data.Kleisli
import cats.data.NonEmptyList
import cats.data.NonEmptyVector
import cats.syntax.all.*

import scala.annotation.tailrec

object Puzzle6 extends Puzzle( 6, Shell.either.sampleAware.reads( Shell.Read.Lines ).returns[String] ):
  case class Pos( x: Int, y: Int ):
    def +( p: Pos ): Pos = Pos( x + p.x, y + p.y )
    def -( p: Pos ): Pos = Pos( x - p.x, y - p.y )
    def repr: String     = s"$x,$y"

  case class Transform( m11: Int, m12: Int, m21: Int, m22: Int ) extends ( Pos => Pos ):
    override def apply( p: Pos ): Pos =
      Pos( m11 * p.x + m12 * p.y, m21 * p.x + m22 * p.y )

    def compose( t: Transform ): Transform =
      Transform(
        m11 * t.m11 + m12 * t.m21,
        m11 * t.m12 + m12 * t.m22,
        m21 * t.m11 + m22 * t.m21,
        m21 * t.m12 + m22 * t.m22
      )

    def inverse: Transform =
      val d = m11 * m22 - m12 * m21 // 1 or -1
      Transform( d * m11, d * m21, d * m12, d * m22 )

    def repr: String =
      def pad( x: Int ): String =
        val s = x.toString
        if ( s.length == 1 ) s" $s" else s
      s"""[ ${pad( m11 )} ${pad( m12 )}
         |  ${pad( m21 )} ${pad( m22 )} ]""".stripMargin

  object Transform:
    val id: Transform   = Transform( 1, 0, 0, 1 )
    val rot: Transform  = Transform( 0, -1, 1, 0 )
    val flip: Transform = Transform( 0, 1, 1, 0 )

    val all: Vector[Transform] =
      val rot2 = rot.compose( rot )
      ( Vector( id, rot, rot2, rot2.compose( rot ) ), Vector( id, flip ) ).mapN( _.compose( _ ) )

  case class Grid( size: Int, rows: Vector[Vector[Int]] ):
    def find( id: Int ): Option[Pos] =
      rows.zipWithIndex.collectFirstSome:
        case ( row, ix ) => row.indexOf( id ).some.filter( _ >= 0 ).map( Pos( _, ix ) )

    def repr: String =
      val idSize: Int   = rows.flatten.maxOption.getOrElse( 0 ).toString.length
      val inter: String =
        val l = " " * ( idSize / 2 )
        val r = " " * ( ( idSize - 1 ) / 2 )
        Vector.fill( size )( "|" ).mkString( l, " " * ( 1 + idSize ), r )
      def center( id: Int ): String =
        val s = id.toString
        val f = idSize - s.length
        " " * ( ( f + 1 ) / 2 ) + s + " " * ( f / 2 )
      def rowRepr( row: Vector[Int] ): String = row.map( center ).mkString( "--" )
      rows.map( rowRepr ).mkString( s"\n$inter\n" )

  case class Connections( from: Int, to: NonEmptyVector[Int] ):
    def links: Map[Int, Vector[Int]] =
      to.foldMap( n => Map( from -> Vector( n ), n -> Vector( from ) ) )

  object parsers:
    import cats.parse.*

    val id: Parser[Int]                  = Numbers.nonNegativeIntString.mapFilter( _.toIntOption )
    val ids: Parser[NonEmptyVector[Int]] = id.repSep( Parser.char( ',' ) ).map( _.toNev )
    val connections: Parser[Connections] = ( id <* Parser.char( '-' ), ids ).mapN( Connections( _, _ ) )

  def parseConnections( in: Vector[String] ): Either[String, Vector[Connections]] =
    in.zipWithIndex
      .traverse:
        case ( line, ix ) =>
          parsers.connections.parseAll( line ).toValidated.leftMap( e => NonEmptyList.one( show"line ${ix + 1}: $e" ) )
      .leftMap: errs =>
        errs.mkString_( "\n" )
      .toEither

  def isSquare( n: Int ): Boolean =
    val q = math.sqrt( n ).toInt
    q * q == n

  def center( initLinks: Map[Int, Vector[Int]] ): Either[String, Int] =
    @tailrec
    def loop( links: Map[Int, Vector[Int]] ): Either[String, Int] =
      links.size match
        case 0 => "empty links".asLeft
        case 1 => links.head._1.asRight
        case n if n % 2 == 1 && isSquare( n ) =>
          val ( outer, inner ) = links.partition( _._2.length < 4 )
          loop( inner.fmap( _.filterNot( outer.contains ) ) )
        case n => s"not a square grid ($n lights)".asLeft

    loop( initLinks )

  override def run( in: Vector[String] ): Kleisli[Either[String, *], Shell.IsSample, String] =
    Kleisli.liftF:
      parseConnections( in )
        .flatMap: connections =>
          center( connections.foldMap( _.links ) )
        .map( _.toString )

  def fixedCoordinates( isSample: Shell.IsSample ): ( Int, Vector[( Int, Pos )] ) =
    isSample match {
      case Shell.IsSample.Sample =>
        ( 7, Vector( 1 -> Pos( 11, 20 ), 2 -> Pos( 10, 22 ), 3 -> Pos( 12, 20 ) ) )
      case Shell.IsSample.Real =>
        ( 2026, Vector( 1 -> Pos( 47, 30 ), 2 -> Pos( 29, 59 ), 3 -> Pos( 56, 35 ) ) )
    }

  def gridOfLinks( initLinks: Map[Int, Vector[Int]] ): Either[String, Grid] =
    val isCorner: ( ( Int, Vector[Int] ) ) => Boolean                               = _._2.length == 2
    def linksTo( target: Int ): ( ( Int, Vector[Int] ) ) => Boolean                 = _._2.contains_( target )
    def isCandidate( candidates: Vector[Int] ): ( ( Int, Vector[Int] ) ) => Boolean = t => candidates.contains_( t._1 )

    @tailrec
    def peelLayer(
        acc: Vector[( Int, Vector[Int] )],
        links: Map[Int, Vector[Int]],
        candidates: List[Vector[Int]]
    ): Either[String, Vector[( Int, Vector[Int] )]] =
      if ( links.isEmpty ) acc.asRight
      else
        val constraints: Vector[( ( Int, Vector[Int] ) ) => Boolean] =
          Vector( acc.lastOption._1F.fold( isCorner )( linksTo ) ) ++
            candidates.headOption.map( isCandidate )
        links.find( t => constraints.forall( _( t ) ) ) match
          case None =>
            s"Failed to connect layer $links to $acc, among $candidates".asLeft
          case Some( t @ ( id, _ ) ) =>
            peelLayer( acc :+ t, links.removed( id ), candidates.drop( 1 ) )

    @tailrec
    def layers(
        links: Map[Int, Vector[Int]],
        acc: Vector[Vector[Int]],
        start12: List[Vector[Int]] // the neightbours of the 2nd and 3rd elements of the previous layer
    ): Either[String, ( Int, Vector[Vector[Int]] )] =
      links.size match
        case 0 => "empty links".asLeft
        case 1 => ( links.head._1, acc ).asRight
        case n if n % 2 == 1 && isSquare( n ) =>
          val ( outer, inner ) = links.partition( _._2.length < 4 )
          peelLayer( Vector.empty, outer, start12 ) match
            case Left( err )    => s"In layer ${outer.fmap( _.mkString( "(", ",", ")" ) )}: $err".asLeft
            case Right( value ) =>
              layers( inner.fmap( _.filterNot( outer.contains ) ), value._1F +: acc, value._2F.slice( 1, 3 ).toList )
        case n => s"not a square grid ($n lights)".asLeft

    @tailrec
    def gridOfLayers( acc: Grid, layers: Vector[Vector[Int]] ): Either[String, Grid] =
      val size = acc.size + 2
      layers.headOption match
        case Some( layer ) if layer.length == 4 * ( size - 1 ) =>
          // layer is (conventionnally) [ s (top), s-2 (right), s (bottom, reversed), s-2 (left, reversed) ]
          val firstRow: Vector[Int]           = layer.take( size )
          val lastRow: Vector[Int]            = layer.slice( 2 * size - 2, 3 * size - 2 ).reverse
          val middleRows: Vector[Vector[Int]] =
            acc.rows.zipWithIndex
              .map:
                case ( row, ix ) =>
                  layer( 4 * size - 5 - ix ) +: ( row :+ layer( size + ix ) )

          gridOfLayers( Grid( size, firstRow +: ( middleRows :+ lastRow ) ), layers.tail )
        case Some( layer ) => s"Incorrect layer size ${layer.size}, expected ${4 * ( size - 1 )}".asLeft
        case None          => acc.asRight

    layers( initLinks, Vector.empty, Nil ).flatMap:
      case ( center, layers ) => gridOfLayers( Grid( 1, Vector( Vector( center ) ) ), layers )

  def translationBetween[A]( from: Vector[Pos], to: Vector[Pos] ): Option[Pos] =
    from
      .align( to )
      .traverse:
        case Ior.Both( p, q ) => ( q - p ).some
        case _                => none
      .map( _.distinct )
      .flatMap:
        case Vector( d ) => d.some
        case _           => none

  def findRefCoordsTransform( grid: Grid, ref: Vector[( Int, Pos )] ): Option[( Transform, Pos )] =
    // (t, m) s.t. t(find(id)) + m == ref(id)
    for
      girdRefPos <- ref._1F.traverse( id => grid.find( id ) )
      trn        <- Transform.all.collectFirstSome: t =>
               translationBetween( girdRefPos.fmap( t ), ref._2F ).tupleLeft( t )
    yield trn

  override def runBonus( in: Vector[String] ): Kleisli[Either[String, *], Shell.IsSample, String] =
    Kleisli: isSample =>
      val ( target: Int, refCoords: Vector[( Int, Pos )] ) = fixedCoordinates( isSample )
      for
        connections  <- parseConnections( in )
        grid         <- gridOfLinks( connections.foldMap( _.links ) )
        ( lin, tsl ) <- findRefCoordsTransform( grid, refCoords ).toRight( "No matching transform" )
        gridCoord    <- grid.find( target ).toRight( s"target $target not found" )
      yield ( lin( gridCoord ) + tsl ).repr
