#!/usr/bin/env python3
"""Run the Pascal regression against a local HTTP server; no external service."""
import base64
import http.server
import pathlib
import struct
import subprocess
import sys
import threading
import zlib

def chunk(kind,data):
    return struct.pack('>I',len(data))+kind+data+struct.pack('>I',zlib.crc32(kind+data)&0xffffffff)
PNG=(b'\x89PNG\r\n\x1a\n'+chunk(b'IHDR',struct.pack('>IIBBBBB',2,2,8,6,0,0,0))+
     chunk(b'IDAT',zlib.compress((b'\0'+b'\xff\0\0\xff'*2)*2))+chunk(b'IEND',b''))
BMP=b'BM'+struct.pack('<IHHI',54,0,0,54)+struct.pack('<IiiHHIIiiII',40,8193,8192,1,24,0,0,0,0,0,0)

class Handler(http.server.BaseHTTPRequestHandler):
    def log_message(self,*args):
        pass
    def do_GET(self):
        if self.path=='/redirect':
            self.send_response(302);self.send_header('Location','/image.png');self.end_headers();return
        if self.path=='/tofile':
            self.send_response(302);self.send_header('Location','file:///does-not-exist');self.end_headers();return
        if self.path=='/missing':
            self.send_response(404);self.end_headers();return
        data={'/image.png':PNG,'/huge.bmp':BMP,'/notimage':b'not an image','/chunked':b'a'*256,'/fixed-large':b'a'*256}.get(self.path,b'')
        self.send_response(200)
        if self.path=='/oversize':self.send_header('Content-Length',str(1024**3))
        elif self.path!='/chunked':self.send_header('Content-Length',str(len(data)))
        self.end_headers()
        try:self.wfile.write(data)
        except (BrokenPipeError,ConnectionResetError):pass

if __name__=='__main__':
    server=http.server.ThreadingHTTPServer(('127.0.0.1',0),Handler)
    thread=threading.Thread(target=server.serve_forever,daemon=True);thread.start()
    try:
        exe=str(pathlib.Path(sys.argv[1]).resolve())
        result=subprocess.run([exe,'http://127.0.0.1:'+str(server.server_port),base64.b64encode(PNG).decode()],timeout=60)
    finally:server.shutdown();server.server_close();thread.join()
    sys.exit(result.returncode)
