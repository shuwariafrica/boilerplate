/*
 * Copyright (c) 2025, 2026 Boilerplate contributors.
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of
 * this software and associated documentation files (the "Software"), to deal in
 * the Software without restriction, including without limitation the rights to
 * use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of
 * the Software, and to permit persons to whom the Software is furnished to do so,
 * subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all
 * copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS
 * FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
 * COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER
 * IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
 * CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */
package docs.resources

import cats.effect.IO

import boilerplate.TypedError
import boilerplate.effect.*

// What resources.md leaves to its reader.
final class Config
final class Db
final class Cache
final class Server
val loadConfig: Eff[ConfigError, Config] = Eff.succeed(Config())
val connect: Eff[DbError, Db] = Eff.succeed(Db())
val connectTo: Config => Eff[DbError, Db] = _ => connect
val closeDb: Db => UEff[Unit] = _ => Eff.unit
val count: Db => UEff[Int] = _ => Eff.succeed(1)
val openCache: Config => UEff[Cache] = _ => Eff.succeed(Cache())
val closeCache: Cache => UEff[Unit] = _ => Eff.unit
val startServer: (Db, Cache) => UEff[Server] = (_, _) => Eff.succeed(Server())
val stopServer: Server => UEff[Unit] = _ => Eff.unit
val worker: Eff[DbError, Unit] = Eff.unit
val rollback: Db => UEff[Boolean] = _ => Eff.succeed(true)
final case class NetError(detail: String) extends TypedError(detail, None)
final class Socket
final class Request
final class Reply
val dial: Host => Eff[NetError, Socket] = _ => Eff.succeed(Socket())
val hangUp: Socket => UEff[Unit] = _ => Eff.unit
val ping: Socket => UEff[Boolean] = _ => Eff.succeed(true)
val query: Request = Request()
val send: (Socket, Request) => Eff[NetError, Reply] = (_, _) => Eff.succeed(Reply())
val record: (Host, Pool.Event) => IO[Unit] = (_, _) => IO.unit
