"""A name server for invented domains: names.py ANSWERS

The JSON file ANSWERS maps each name to its successive answers, of which the last one is repeated.
An answer is a list of addresses, or null if the server should stay silent.
Each query is printed as one line with the name and the type.
"""

import collections
import ipaddress
import json
import sys
import time

from dnslib import AAAA, QTYPE, RCODE, RR, A
from dnslib.dns import DNSError
from dnslib.server import BaseResolver, DNSLogger, DNSServer

TYPES = {4: A, 6: AAAA}


class Names(BaseResolver):
    def __init__(self, answers):
        self.answers = answers
        self.asked = collections.Counter()

    def resolve(self, request, handler):
        reply = request.reply()
        name = str(request.q.qname).rstrip(".").lower()
        kind = QTYPE[request.q.qtype]
        # One string, since the queries of a lookup run in threads of their own and would mix their parts.
        print(f"{name} {kind}\n", end="", flush=True)
        if name not in self.answers:
            reply.header.rcode = RCODE.NXDOMAIN
            return reply

        answers = self.answers[name]
        addresses = answers[min(self.asked[name, kind], len(answers) - 1)]
        self.asked[name, kind] += 1
        if addresses is None:
            raise DNSError("This name gets no reply.")
        for address in map(ipaddress.ip_address, addresses):
            data = TYPES[address.version]
            if data.__name__ == kind:
                # The library doesn’t understand every notation of an address, but its bytes.
                reply.add_answer(RR(name, request.q.qtype, rdata=data(tuple(address.packed))))
        return reply


with open(sys.argv[1]) as file:
    names = Names(json.load(file))
for tcp in [False, True]:
    server = DNSServer(names, port=53, tcp=tcp, logger=DNSLogger(logf=lambda _: None))
    server.start_thread()
while True:
    time.sleep(3600)
