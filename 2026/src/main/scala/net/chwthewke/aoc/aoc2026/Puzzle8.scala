package net.chwthewke.aoc
package aoc2026

import cats.data.Chain
import cats.syntax.all.*
import scala.annotation.tailrec

object Puzzle8 extends Puzzle( 8, Shell.either.reads( Shell.Read.Trimmed ).returns[String] ):

  case class Parameters( seed: String, start: Int, length: Int )

  object parsers:
    import cats.parse.*

    val int: Parser[Int]     = Numbers.nonNegativeIntString.mapFilter( _.toIntOption )
    val seed: Parser[String] = Parser.charWhere( c => c >= 'a' && c <= 'z' ).rep.string
    val nl: Parser[Unit]     = Rfc5234.lf | ( Rfc5234.cr *> Rfc5234.lf )
    val ws: Parser[Unit]     = Rfc5234.wsp.rep.void

    val parameters: Parser[Parameters] =
      (
        Parser.string( "Seed:" ) *> ws *> seed <* nl,
        Parser.string( "Password start:" ) *> ws *> int <* nl,
        Parser.string( "Password length:" ) *> ws *> int <* nl.?
      ).mapN( Parameters( _, _, _ ) )

  def parseParameters( in: String ): Either[String, Parameters] =
    parsers.parameters
      .parseAll( in )
      .leftMap( _.show )

  def passwordOf( parameters: Parameters ): String =
    val start = parameters.start - 1
    val end   = start + parameters.length
    @tailrec
    def loop( ctr: Int, state: Chain[Char] ): String =
      // println( state )
      if ( state.length >= end ) state.iterator.slice( start, end ).mkString
      else
        val nextState: Chain[Char] = state.concat( state.drop( ctr - 1 ).take( ctr ).reverse )
        loop( ctr + 1, nextState )
    loop( 1, Chain.apply( parameters.seed* ) )

  override def run( in: String ): Either[String, String] =
    parseParameters( in ).map( passwordOf )

  // size after n steps
  // sz(n) = |S| + n*(n+1)/2
  // p(a) =
  //   - S(a) if a < |S|
  //   - otherwise,
  //     ∃!N s.t sz(N) > a >= sz(N-1)
  //     -- then P[sz(N-1) .. sz(N)[ = rev(P[N-1..2*N-1[)
  //     -- sz(N-1) -> 2*(N-1)
  //     -- sz(N)-1 -> N-1
  //     p(sz(N-1)+2*(N-1)-a)

  // i: 0-based index
  // returns (N, sz(N)) s.t. sz(N) <= i < sz(N+1)
  def segmentOf( i: Long, seedLength: Int ): Option[( Long, Long )] =
    def sizeAfter( n: Long ): Long =
      seedLength.toLong + n * ( n + 1 ) / 2
    @tailrec
    def loop( k: Long ): Option[( Long, Long )] =
      if ( k < 0L ) none
      else
        val szk = sizeAfter( k )
        if ( szk <= i )
          ( k, szk ).some
        else
          loop( k - 1 )

    if ( i >= seedLength )
      loop( math.sqrt( ( 2L * ( i - seedLength ) ).toDouble ).ceil.toLong )
    else none

  def reducePasswordIndex( i: Long, seedLength: Int ): Option[Long] =
    segmentOf( i, seedLength ).map:
      case ( k, szk ) => szk + 2 * k - i

  def passwordCharAt( i: Long, seed: String ): Char =
    val seedLength = seed.length
    @tailrec
    def loop( j: Long ): Char =
      reducePasswordIndex( j, seedLength ) match
        case None      => seed( j.toInt )
        case Some( k ) => loop( k )
    loop( i )

  val pad: Long = 100000000000000L

  def bonusPasswordOf( parameters: Parameters ): String =
    parameters.start
      .until( parameters.start + parameters.length )
      .map( i => passwordCharAt( i.toLong - 1L + pad, parameters.seed ) )
      .mkString

  override def runBonus( in: String ): Either[String, String] =
    parseParameters( in ).map( bonusPasswordOf )
