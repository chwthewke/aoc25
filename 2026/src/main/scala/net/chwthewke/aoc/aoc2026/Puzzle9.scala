package net.chwthewke.aoc
package aoc2026

import cats.syntax.all.*
import scala.collection.immutable.SortedSet

object Puzzle9 extends Puzzle( 9, Shell.either.reads( Shell.Read.Lines ).returns[Long] ):

  enum Trace( val repr: Char, val printUs: Int ):
    case Obstruction extends Trace( '#', 0 )
    case Damaged     extends Trace( '.', 0 )
    case Horizontal  extends Trace( '-', 2 )
    case Vertical    extends Trace( '|', 3 )
    case TopRight    extends Trace( 'F', 5 )
    case TopLeft     extends Trace( '7', 7 )
    case BottomLeft  extends Trace( 'J', 11 )
    case BottomRight extends Trace( 'L', 13 )

  object Trace:
    val all: Vector[Trace]            = values.toVector
    private val map: Map[Char, Trace] = all.fproductLeft( _.repr ).toMap

    def of( c: Char ): Option[Trace] = map.get( c )

  case class Pos( x: Int, y: Int )

  case class Cell( pos: Pos, trace: Trace ):
    def printTime: Long =
      ( 1L + pos.x.toLong * 1000L + pos.y.toLong ) * trace.printUs.toLong

  class Grid private ( val rows: Vector[Vector[Trace]] ) extends Iterable[Cell] with ( Pos => Option[Trace] ):
    def height: Int = rows.length
    def width: Int  = if ( height == 0 ) 0 else rows.head.length

    def apply( pos: Pos ): Option[Trace] =
      if ( pos.x < 0 || pos.y < 0 ) none
      else if ( pos.y >= height ) none
      else
        val row = rows( pos.y )
        if ( pos.x >= row.length ) none
        else row( pos.x ).some

    override def iterator: Iterator[Cell] =
      for
        j <- rows.indices.iterator
        i <- rows( j ).indices.iterator
      yield Cell( Pos( i, j ), rows( j )( i ) )

  object Grid:
    def apply( rows: Vector[Vector[Trace]] ): Either[String, Grid] =
      val widths = rows.map( _.length ).to( SortedSet )
      if ( widths.size > 1 ) Left( s"Misaligned rows (lengths ${widths.mkString( ", " )}" )
      else Right( new Grid( rows ) )

    def parse( rows: Vector[String] ): Either[String, Grid] =
      rows.zipWithIndex
        .traverse:
          case ( row, y ) =>
            row.toVector.zipWithIndex.traverse:
              case ( c, x ) =>
                Trace.of( c ).toValidNel( s"'$c' @ ${y + 1}:${x + 1} " ).toValidatedNel
        .toEither
        .leftMap( ics => ics.flatten.mkString_( "Invalid cells ", ", ", "" ) )
        .flatMap( apply )

  override def run( in: Vector[String] ): Either[String, Long]      = ???
  override def runBonus( in: Vector[String] ): Either[String, Long] = ???
