/*
 * %CopyrightBegin%
 *
 * SPDX-License-Identifier: Apache-2.0
 *
 * SPDX-FileCopyrightText: Copyright 2026 Erlang/OTP and its contributors
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 * %CopyrightEnd%
 */

import java.lang.reflect.Field;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

import com.ericsson.otp.erlang.OtpCookedConnection;
import com.ericsson.otp.erlang.OtpErlangExit;
import com.ericsson.otp.erlang.OtpErlangObject;
import com.ericsson.otp.erlang.OtpMbox;
import com.ericsson.otp.erlang.OtpNode;
import com.ericsson.otp.erlang.OtpNodeStatus;

public class LinkTables {

    /*
      Implements java side of the test cases ended_links and
      connection_lost_with_links in jinterface_SUITE.erl

      A link between two nodes has an entry in the link table of the
      mailbox and one in the link table of the connection. The tables
      are not public, so they are read using reflection.
    */

    private static final int ended_links = 1;
    private static final int connection_lost_with_links = 2;

    private static final int local_close = 0;
    private static final int remote_close = 1;
    private static final int local_unlink = 2;
    private static final int remote_unlink = 3;
    private static final int local_unlink_close = 4;
    private static final int local_unlink_link_close = 5;
    private static final String[] how = {
        "local mailbox closes",
        "remote mailbox closes",
        "local mailbox unlinks",
        "remote mailbox unlinks",
        "local mailbox unlinks and closes",
        "local mailbox unlinks, links and closes"
    };

    private static final int links = 20;
    private static final int timeout = 3000;

    public static void main(final String argv[]) throws Exception {
        boolean ok = true;

        switch (Integer.parseInt(argv[2])) {
        case ended_links:
            for (int i = 0; i < how.length; i++) {
                ok &= endLinks(i);
            }
            break;
        case connection_lost_with_links:
            ok = loseConnection();
            break;
        default:
            ok = false;
            break;
        }

        System.exit(ok ? 0 : 1);
    }

    /*
     * End links in one of the ways above. After that there should
     * be no entries left on any side.
     */
    private static boolean endLinks(final int type) throws Exception {
        final OtpNode a = new OtpNode("javanode_a" + type);
        final OtpNode b = new OtpNode("javanode_b" + type);
        final OtpMbox[] local = new OtpMbox[links];
        final OtpMbox[] remote = new OtpMbox[links];
        link(a, b, local, remote);

        for (int i = 0; i < links; i++) {
            switch (type) {
            case local_close:
                local[i].close();
                break;
            case remote_close:
                remote[i].close();
                break;
            case local_unlink:
                local[i].unlink(remote[i].self());
                break;
            case remote_unlink:
                remote[i].unlink(local[i].self());
                break;
            case local_unlink_close:
                local[i].unlink(remote[i].self());
                local[i].close();
                break;
            case local_unlink_link_close:
                local[i].unlink(remote[i].self());
                local[i].link(remote[i].self());
                local[i].close();
                break;
            }
        }

        final boolean ok = waitForLinks(how[type], a, b, local, remote, 0);
        a.close();
        b.close();
        return ok;
    }

    /*
     * When the connection is lost, each linked mailbox should get an exit
     * signal, but there is no reason to connect to the other node again.
     */
    private static boolean loseConnection() throws Exception {
        final OtpNode a = new OtpNode("javanode_a");
        final OtpNode b = new OtpNode("javanode_b");
        final OtpMbox[] local = new OtpMbox[links];
        final OtpMbox[] remote = new OtpMbox[links];
        final AtomicInteger attempts = new AtomicInteger();

        link(a, b, local, remote);
        a.registerStatusHandler(new OtpNodeStatus() {
                @Override
                public void connAttempt(final String node,
                                        final boolean incoming,
                                        final Object info) {
                    attempts.incrementAndGet();
                }
            });
        b.close();

        for (int i = 0; i < links; i++) {
            try {
                final OtpErlangObject o = local[i].receive(timeout);
                System.out.println("No exit signal, got: " + o);
                return false;
            } catch (final OtpErlangExit e) {
                if (!"noconnection".equals(e.reason().toString())) {
                    System.out.println("Wrong exit reason: " + e.reason());
                    return false;
                }
            }
        }

        System.out.println("Attempts to connect again: " + attempts.get());
        return attempts.get() == 0;
    }

    private static void link(final OtpNode a, final OtpNode b,
                             final OtpMbox[] local, final OtpMbox[] remote)
        throws Exception {
        for (int i = 0; i < links; i++) {
            local[i] = a.createMbox();
            remote[i] = b.createMbox();
            local[i].link(remote[i].self());
        }
        if (!waitForLinks("link", a, b, local, remote, links)) {
            throw new Exception("Failed to set up links");
        }
    }

    private static boolean waitForLinks(final String what,
                                        final OtpNode a, final OtpNode b,
                                        final OtpMbox[] local,
                                        final OtpMbox[] remote,
                                        final int expected) throws Exception {
        final long end = System.currentTimeMillis() + timeout;
        int[] n;
        boolean ok;

        do {
            Thread.sleep(10);
            n = new int[] { mboxLinks(local), connectionLinks(a, b),
                            mboxLinks(remote), connectionLinks(b, a) };
            ok = true;
            for (int i = 0; i < n.length; i++) {
                ok &= n[i] == expected;
            }
        } while (!ok && System.currentTimeMillis() < end);

        System.out.println(what + ": expected " + expected + " links;"
                           + " local mailboxes " + n[0]
                           + ", local connection " + n[1]
                           + ", remote mailboxes " + n[2]
                           + ", remote connection " + n[3]);
        return ok;
    }

    private static int mboxLinks(final OtpMbox[] mboxes) throws Exception {
        int n = 0;
        for (int i = 0; i < mboxes.length; i++) {
            n += count(OtpMbox.class, mboxes[i]);
        }
        return n;
    }

    private static int connectionLinks(final OtpNode from, final OtpNode to)
        throws Exception {
        final Map<?, ?> connections =
            (Map<?, ?>) get(OtpNode.class, from, "connections");
        return count(OtpCookedConnection.class, connections.get(to.node()));
    }

    private static int count(final Class<?> c, final Object o)
        throws Exception {
        final Object table = get(c, o, "links");
        return ((Integer) get(table.getClass(), table, "count")).intValue();
    }

    private static Object get(final Class<?> c, final Object o,
                              final String name) throws Exception {
        final Field f = c.getDeclaredField(name);
        f.setAccessible(true);
        return f.get(o);
    }
}
