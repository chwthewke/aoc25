package net.chwthewke.aoc
package aoc2025

import cats.Show
import cats.data.Chain
import cats.parse.Numbers
import cats.parse.Parser
import cats.parse.Rfc5234
import cats.syntax.all.*
import scala.annotation.tailrec
import scala.collection.immutable.BitSet

object Puzzle10 extends Puzzle( 10, Shell.either ):
  object parsers:
    val indicator: Parser[Boolean] =
      Parser.oneOf( Parser.char( '.' ).as( false ) :: Parser.char( '#' ).as( true ) :: Nil )
    val indicators: Parser[( Int, BitSet )] =
      indicator.rep
        .between( Parser.char( '[' ), Parser.char( ']' ) )
        .map: nel =>
          (
            nel.length,
            nel.zipWithIndex.foldLeft( BitSet.empty ):
              case ( acc, ( b, ix ) ) => if ( b ) acc.incl( ix ) else acc
          )

    val wiring: Parser[BitSet] =
      Numbers.nonNegativeIntString
        .mapFilter( _.toIntOption )
        .repSep( Parser.char( ',' ) )
        .between( Parser.char( '(' ), Parser.char( ')' ) )
        .map: nel =>
          nel.toList.to( BitSet )

    val wirings: Parser[Vector[BitSet]] =
      wiring.repSep( Rfc5234.wsp.rep ).map( _.toList.toVector )

    val joltages: Parser[Vector[Int]] =
      Numbers.nonNegativeIntString
        .mapFilter( _.toIntOption )
        .repSep( Parser.char( ',' ) )
        .between( Parser.char( '{' ), Parser.char( '}' ) )
        .map( _.toList.toVector )

    val machine: Parser[Machine] =
      (
        indicators <* Rfc5234.wsp.rep0,
        wirings <* Rfc5234.wsp.rep0,
        joltages
      ).mapN:
        case ( ( n, i ), w, j ) => Machine( n, i, w, j )

  case class Joltages( values: Vector[Int] ):
    def distSq( other: Joltages ): Int =
      values
        .zip( other.values )
        .foldMap:
          case ( j, k ) => ( j - k ) * ( j - k )

    def add( press: BitSet ): Joltages =
      Joltages(
        values.zipWithIndex.map:
          case ( j, i ) => if ( press( i ) ) j + 1 else j
      )

    def neighbours( wirings: Vector[BitSet], target: Joltages ): Vector[Joltages] =
      wirings
        .map( wiring => add( wiring ) )
        .filter( j => j.values.zip( target.values ).forall { case ( x, t ) => x <= t } )

  case class SearchState( seen: Set[Joltages], open: Chain[( Joltages, Int )] )

  case class Machine( width: Int, goal: BitSet, wirings: Vector[BitSet], joltages: Vector[Int] ):
    private def showBitSet( c: Char )( s: BitSet ): String =
      ( 0 until width ).map( ix => if ( s( ix ) ) c else "." ).mkString
    override def toString: String =
      val indicatorsTxt = showBitSet( '#' )( goal )
      val joltagesTxt   = joltages.mkString_( "," )

      s"""[$indicatorsTxt] {$joltagesTxt}
         | ${wirings.map( showBitSet( 'x' )( _ ) ).mkString( "\n " )}
         |""".stripMargin

    def isActivatedBy( presses: BitSet ): Boolean =
      presses.foldLeft( BitSet.empty )( ( acc, ix ) => acc.xor( wirings( ix ) ) ) == goal

    def solve: Option[Int] =
      iteratePartsBySize( wirings.length )
        .find( isActivatedBy )
        .map: presses =>
          println(
            s"""[${showBitSet( '#' )( goal )}]
               | ${presses.iterator.map( wirings( _ ) ).map( showBitSet( 'x' ) ).mkString( "\n " )}
               |""".stripMargin
          )
          presses.size

    def solveJoltages: Option[Int] =
      @tailrec
      def go( state: SearchState ): Option[Int] =
        state.open.uncons match
          case None                          => none
          case Some( ( ( cand, p ), tail ) ) =>
            if ( cand.values == joltages ) p.some
            else if ( state.seen( cand ) ) go( state.copy( open = tail ) )
            else
              val neighbours =
                Chain.fromSeq( cand.neighbours( wirings, Joltages( joltages ) ).tupleRight( p + 1 ) )
              go( SearchState( state.seen + cand, tail.concat( neighbours ) ) )

      go( SearchState( Set.empty, Chain.one( ( Joltages( joltages.as( 0 ) ), 0 ) ) ) )

  object Machine:
    given Show[Machine] = Show.fromToString

  def iteratePartsBySize( n: Int ): Iterator[BitSet] =
    // iterate the parts of [0, k-1] of size s
    def iterate( s: Int, k: Int ): Iterator[BitSet] =
      if ( k <= 0 )
        Iterator.empty
      else if ( s == 0 )
        Iterator( BitSet.empty )
      else if ( s == 1 )
        ( 0 until k ).iterator.map( x => BitSet( x ) )
      else
        ( 0 until k ).iterator.flatMap( m => iterate( s - 1, m ).map( _ ++ Iterator( m ) ) )
    ( 0 to n ).iterator.flatMap( iterate( _, n ) )

  def parseMachines( in: Vector[String] ): Either[String, Vector[Machine]] =
    in.traverse( line => parsers.machine.parseAll( line ).leftMap( err => s"Parse error in $line: ${err.show}" ) )

  override def run( in: Vector[String] ): Either[String, Int] =
    parseMachines( in )
      .flatMap: machines =>
        machines
          .traverse( m => m.solve.toRight( s"Not solved:\n$m" ) )
          .map( _.sum )

  override def runBonus( in: Vector[String] ): Either[String, Int] =
    parseMachines( in )
      .flatMap: machines =>
        machines.zipWithIndex
          .traverse:
            case ( m, ix ) =>
              val r = m.solveJoltages.toRight( s"Not solved:\n$m" )
              r match
                case Left( err )    => println( err )
                case Right( value ) => println( s"machine ${ix + 1} solved in $value" )
              r
          .map( _.sum )
