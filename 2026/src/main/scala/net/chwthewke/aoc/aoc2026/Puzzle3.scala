package net.chwthewke.aoc
package aoc2026

import cats.data.NonEmptyList
import cats.syntax.all.*

object Puzzle3
    extends Puzzle( 3, Shell.either.reads( Shell.Read.All ).withBonusInput( forSample = true ).returns[String] ):

  case class Grid( width: Int, rows: Vector[Vector[Int]] ):
    val trees: Vector[( Int, Int )] =
      rows.zipWithIndex.foldMap:
        case ( r, j ) => r.tupleRight( j )
    val treeSet: Set[( Int, Int )] = trees.to( Set )

  object Grid:
    def apply( lines: NonEmptyList[NonEmptyList[Boolean]] ): Option[Grid] =
      val lengths = lines.map( _.length )
      if ( lengths.minimum != lengths.maximum )
        none
      else
        Grid(
          lengths.head,
          lines.toList.toVector.map: line =>
            line.zipWithIndex.foldMap:
              case ( b, ix ) => if ( b ) Vector( ix ) else Vector.empty[Int]
        ).some

  object parsers:
    import cats.parse.*
    val tree: Parser[Unit]                  = Parser.char( '#' )
    val ground: Parser[Unit]                = Parser.char( '.' )
    val cell: Parser[Boolean]               = tree.as( true ).orElse( ground.as( false ) )
    val line: Parser[NonEmptyList[Boolean]] = cell.rep
    val nl: Parser[Unit]                    = Rfc5234.crlf | Rfc5234.lf
    val grid: Parser[Grid]                  = line.repSep( nl ).mapFilter( Grid( _ ) )
    val grids: Parser[Vector[Grid]]         = grid.repSep( nl.rep( 2 ).backtrack ).map( _.toList.toVector ) <* nl.rep0

  def parseGrids( input: String ): Either[String, Vector[Grid]] =
    parsers.grids.parseAll( input ).leftMap( _.show )

  def squares( grid: Grid ): Int =
    def pairs( row: Vector[Int] ): Set[( Int, Int )] =
      (
        for
          i <- row.indices.iterator
          j <- ( ( i + 1 ) until row.length ).iterator
        yield ( row( i ), row( j ) )
      ).toSet

    val rowPairs: Vector[Set[( Int, Int )]] = grid.rows.map( pairs )
    (
      for
        ( r1, i )      <- rowPairs.iterator.zipWithIndex
        p @ ( x1, x2 ) <- r1.iterator
        j = i + x2 - x1
      yield if ( j < rowPairs.length && rowPairs( j ).contains( p ) ) 1 else 0
    ).sum

  override def run( in: String ): Either[String, String] =
    parseGrids( in ).map: grids =>
      grids.map( squares ).mkString( "\n" )

  def rotatedSquares( grid: Grid ): Int =
    val count: Iterator[Int] =
      for
        ( x1, y1 ) <- grid.trees.iterator
        ( x2, y2 ) <- grid.trees.iterator if y2 > y1 && x2 >= x1
      yield
        val ( dx, dy ) = ( y1 - y2, x2 - x1 )
        val r          = ( x1 + dx, y1 + dy )
        val s          = ( x2 + dx, y2 + dy )
        if ( grid.treeSet.contains( r ) && grid.treeSet.contains( s ) ) 1 else 0
    count.sum

  override def runBonus( in: String ): Either[String, String] =
    parseGrids( in ).map: grids =>
      grids.map( rotatedSquares ).mkString( "\n" )
