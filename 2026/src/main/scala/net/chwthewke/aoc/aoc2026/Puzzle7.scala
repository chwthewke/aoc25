package net.chwthewke.aoc
package aoc2026

import cats.data.NonEmptyList
import cats.data.Validated
import cats.syntax.all.*

import scala.annotation.tailrec
import scala.collection.immutable.SortedMap

object Puzzle7 extends Puzzle( 7, Shell.either.reads( Shell.Read.Lines ).returns[String] ):
  case class Pos( x: Long, y: Long ):
    def +( that: Pos ): Pos     = Pos( x + that.x, y + that.y )
    def halfwayTo( other: Pos ) = Pos( ( x + other.x ) / 2, ( y + other.y ) / 2 )
    def repr: String            = s"$x,$y"

  enum Constraint:
    case At( pos: Pos )
    case From( tsl: Pos, id: Identifier )
    case Between( first: Identifier, second: Identifier )

  object parsers:
    import cats.parse.*

    val identifier: Parser[Identifier] =
      Parser.charWhere( c => c >= 'A' && c <= 'Z' ).rep.string.map( Identifier.fromString )

    val nonNegativeLong: Parser[Long] = Numbers.nonNegativeIntString.mapFilter( _.toLongOption )
    val signedLong: Parser[Long]      =
      ( Parser.charIn( '+', '-' ).?.with1 *> Numbers.nonNegativeIntString ).string.mapFilter( _.toLongOption )

    def posOf( coord: Parser[Long] ): Parser[Pos] = ( coord, Parser.char( ',' ) *> coord ).mapN( Pos( _, _ ) )

    val nonNegativePos: Parser[Pos] = posOf( nonNegativeLong )
    val signedPos: Parser[Pos]      = posOf( signedLong )

    val constraint: Parser[Constraint] =
      Parser.oneOf(
        Parser.string( "at" ) *> Rfc5234.wsp.rep *> nonNegativePos.map( Constraint.At( _ ) ) ::
          (
            Parser.string( "between" ) *> Rfc5234.wsp.rep *> identifier,
            Rfc5234.wsp.rep *> Parser.string( "and" ) *> Rfc5234.wsp.rep *> identifier
          ).mapN( Constraint.Between( _, _ ) ) ::
          ( signedPos, Rfc5234.wsp.rep *> Parser.string( "from" ) *> Rfc5234.wsp.rep *> identifier )
            .mapN( Constraint.From( _, _ ) ) ::
          Nil
      )

    val constraintDecl: Parser[( Identifier, Constraint )] =
      ( identifier, Rfc5234.wsp.rep *> Parser.string( "is" ) *> Rfc5234.wsp.rep *> constraint ).tupled

  @tailrec
  def solveIdentifiers(
      constraints: Map[Identifier, Constraint],
      facts: Map[Identifier, Option[Pos]],
      stack: List[Identifier]
  ): Map[Identifier, Option[Pos]] =
    println( s"stack: ${stack.mkString( " " )}" )
    stack match
      case Nil          => facts
      case head :: tail =>
        def known( p: Option[Pos] ): Map[Identifier, Option[Pos]] =
          println( s"$head -> ${p.fold( "⊥" )( _.repr )}" )
          facts.updated( head, p )
        def unknown( ids: List[Identifier] ): List[Identifier] =
          println( s"? ${ids.mkString( " " )}" )
          ids.foldRight( stack )( _ :: _ )
        facts.get( head ) match
          case Some( _ ) => solveIdentifiers( constraints, facts, tail )
          case None      =>
            constraints.get( head ) match
              case None                               => solveIdentifiers( constraints, known( none ), tail )
              case Some( Constraint.At( p ) )         => solveIdentifiers( constraints, known( p.some ), tail )
              case Some( Constraint.Between( a, b ) ) =>
                ( facts.get( a ).toValidNel( a ), facts.get( b ).toValidNel( b ) )
                  .mapN( ( p, q ) => ( p, q ).mapN( _.halfwayTo( _ ) ) ) match
                  case Validated.Valid( p )   => solveIdentifiers( constraints, known( p ), tail )
                  case Validated.Invalid( e ) => solveIdentifiers( constraints, facts, unknown( e.toList ) )
              case Some( Constraint.From( p, a ) ) =>
                facts.get( a ) match
                  case Some( q ) => solveIdentifiers( constraints, known( q.map( p + _ ) ), tail )
                  case None      => solveIdentifiers( constraints, facts, unknown( a :: Nil ) )

  def solve( constraints: Map[Identifier, Constraint], target: Identifier ): Either[String, Pos] =
    solveIdentifiers( constraints, Map.empty, target :: Nil )
      .get( target )
      .toRight( s"Not found $target" )
      .flatMap( _.toRight( s"No solution for $target" ) )

  override def run( in: Vector[String] ): Either[String, String] =
    in
      .traverse( parsers.constraintDecl.parseAll( _ ).leftMap( _.show ) )
      .flatMap( cs => solve( cs.toMap, Identifier.fromString( "SHOVEL" ) ) )
      .map( _.repr )

  def findCross( facts: Map[Identifier, Option[Pos]] ): Option[Pos] =
    val points: Vector[Pos]               = facts.values.toVector.flattenOption
    val byCol: SortedMap[Long, Set[Long]] = points.foldMap( p => SortedMap( p.x -> Set( p.y ) ) )
    @tailrec
    def loop( acc: Map[Long, Set[Long]], x1: Long, col1: Set[Long] ): Option[Pos] =
      if ( acc.isEmpty ) none
      else
        val result = acc
          .collectFirst {
            case ( x2, col2 ) if col1.intersect( col2 ).size == 2 =>
              Pos( x1 + x2 / 2, col1.intersect( col2 ).sum / 2 )
          }

        result match
          case Some( p ) => Some( p )
          case None      => loop( acc.tail, acc.head._1, acc.head._2 )

    if ( byCol.isEmpty ) none
    else loop( byCol.tail, byCol.head._1, byCol.head._2 )

  def rotatedSquares( points: Iterable[Pos], pointSet: Pos => Boolean ): Option[Pos] =
    val candidates: Iterator[( Pos, Pos, Pos, Pos )] =
      for
        p @ Pos( x1, y1 ) <- points.iterator
        q @ Pos( x2, y2 ) <- points.iterator if y2 > y1 && x2 >= x1
      yield
        val v = Pos( y1 - y2, x2 - x1 )
        ( p, q, q + v, p + v )

    candidates.collectFirst:
      case ( p, q, r, s ) if pointSet( r ) && pointSet( s ) =>
        p.halfwayTo( r )

  def findAnyCross( facts: Map[Identifier, Option[Pos]] ): Option[Pos] =
    val pointSet: Set[Pos] = facts.values.collect { case Some( v ) => v }.toSet
    rotatedSquares( pointSet, pointSet )

  def solveAndFindCross( constraints: Map[Identifier, Constraint] ): Option[Pos] =
    @tailrec
    def loop( facts: Map[Identifier, Option[Pos]] ): Option[Pos] =
      findAnyCross( facts ) match
        case Some( value ) => value.some
        case None          =>
          val nextIdOpt = constraints.keySet.diff( facts.keySet ).headOption
          nextIdOpt match
            case Some( nextId ) =>
              val nextFacts = solveIdentifiers( constraints, facts, nextId :: Nil )
              loop( nextFacts )
            case None => none
    loop( Map.empty )

  override def runBonus( in: Vector[String] ): Either[String, String] =
    in
      .traverse( parsers.constraintDecl.parseAll( _ ).leftMap( _.show ) )
      .flatMap: constraints =>
        solveAndFindCross( constraints.toMap ).map( _.repr ).toRight( "Couldn't find quantum uncertainty" )

opaque type Identifier = String

object Identifier:
  def fromString( s: String ): Identifier = s

  extension ( self: Identifier ) def value: String = self
