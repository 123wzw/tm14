#!/usr/bin/env python3
"""
DSP eDSL Compiler HTTP Server
A simple HTTP server that serves the frontend and handles compilation requests
by invoking the Haskell dsp-compiler binary.
"""

import http.server
import socketserver
import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path

PORT = 8000
HASKELL_BUILD_DIR = Path(__file__).parent.parent / "haskell"
DSP_COMPILER_BIN = HASKELL_BUILD_DIR / ".stack-work" / "install" / "bin" / "dsp-compiler.exe"

# Fallback: look in PATH if not in stack build dir
if not DSP_COMPILER_BIN.exists():
    DSP_COMPILER_BIN = Path("dsp-compiler.exe")

class DSPCompilerHandler(http.server.SimpleHTTPRequestHandler):
    def __init__(self, *args, **kwargs):
        super().__init__(*args, directory=str(Path(__file__).parent), **kwargs)

    def do_POST(self):
        if self.path == "/compile":
            self.handle_compile()
        else:
            self.send_error(404, "Not Found")

    def handle_compile(self):
        try:
            content_length = int(self.headers['Content-Length'])
            post_data = self.rfile.read(content_length)
            compile_request = json.loads(post_data.decode('utf-8'))

            with tempfile.NamedTemporaryFile(mode='w', suffix='.json', delete=False) as f:
                json.dump(compile_request['graph'], f)
                input_file = f.name

            opt_level = compile_request.get('optLevel', 'O2')

            try:
                result = subprocess.run(
                    [str(DSP_COMPILER_BIN), 'compile', input_file, '-O', opt_level],
                    capture_output=True,
                    text=True,
                    timeout=30
                )

                os.unlink(input_file)

                if result.returncode == 0:
                    response = {
                        'success': True,
                        'llvmIR': result.stdout.strip()
                    }
                else:
                    response = {
                        'success': False,
                        'error': result.stderr.strip() or 'Compilation failed'
                    }

            except FileNotFoundError:
                os.unlink(input_file)
                response = {
                    'success': True,
                    'llvmIR': self.generate_mock_llvm(compile_request['graph']),
                    'warning': 'Using mock LLVM IR generation (dsp-compiler not found). '
                               'Build the Haskell project first for real compilation.'
                }
            except subprocess.TimeoutExpired:
                os.unlink(input_file)
                response = {
                    'success': False,
                    'error': 'Compilation timed out'
                }
            except Exception as e:
                if os.path.exists(input_file):
                    os.unlink(input_file)
                response = {
                    'success': False,
                    'error': f'Server error: {str(e)}'
                }

            self.send_json_response(response)

        except Exception as e:
            response = {
                'success': False,
                'error': f'Invalid request: {str(e)}'
            }
            self.send_json_response(response)

    def generate_mock_llvm(self, graph):
        """Generate a mock LLVM IR for demonstration purposes."""
        nodes = graph.get('nodes', [])
        node_count = len(nodes)

        ir = f"""; ModuleID = 'dsp_module'
target triple = "wasm32-unknown-unknown"
target datalayout = "e-m:e-p:32:32-i64:64-n32:64-S128"

; DSP Graph with {node_count} nodes
; Mock LLVM IR generated for demonstration

define void @dsp_process(double* %input, double* %output, i32 %length) {{
entry:
  %length_check = icmp sgt i32 %length, 0
  br i1 %length_check, label %loop, label %exit

loop:
  %i = phi i32 [ 0, %entry ], [ %i_next, %loop_body ]
  %i_next = add i32 %i, 1
  %done = icmp eq i32 %i_next, %length
  br i1 %done, label %exit, label %loop_body

loop_body:
  ; Load input
  %input_idx = getelementptr inbounds double, double* %input, i32 %i
  %in_val = load double, double* %input_idx

  ; Process signal (mock processing)
  %processed = fadd double %in_val, 0.0

  ; Store output
  %output_idx = getelementptr inbounds double, double* %output, i32 %i
  store double %processed, double* %output_idx

  br label %loop

exit:
  ret void
}}

; DSP Node information:
"""
        for node in nodes:
            op = node.get('op', 'unknown')
            node_id = node.get('id', 'unknown')
            ir += f";   Node {node_id}: {op}\n"

        return ir

    def send_json_response(self, data):
        response = json.dumps(data).encode('utf-8')
        self.send_response(200)
        self.send_header('Content-Type', 'application/json')
        self.send_header('Content-Length', str(len(response)))
        self.send_header('Access-Control-Allow-Origin', '*')
        self.end_headers()
        self.wfile.write(response)

    def end_headers(self):
        self.send_header('Access-Control-Allow-Origin', '*')
        self.send_header('Access-Control-Allow-Methods', 'GET, POST, OPTIONS')
        self.send_header('Access-Control-Allow-Headers', 'Content-Type')
        super().end_headers()

    def do_OPTIONS(self):
        self.send_response(200)
        self.end_headers()

def main():
    parser = None
    port = PORT

    if len(sys.argv) > 1:
        try:
            port = int(sys.argv[1])
        except ValueError:
            print(f"Invalid port: {sys.argv[1]}")
            print(f"Usage: {sys.argv[0]} [port]")
            sys.exit(1)

    print(f"DSP eDSL Compiler Server")
    print(f"========================")
    print(f"Serving on: http://localhost:{port}")
    print(f"Web root: {Path(__file__).parent}")
    print(f"Compiler: {DSP_COMPILER_BIN}")
    print(f"")
    print(f"Available endpoints:")
    print(f"  GET  /              - Visual programming editor")
    print(f"  POST /compile       - Compile DSP graph to LLVM IR")
    print(f"")
    print("Press Ctrl+C to stop")

    with socketserver.TCPServer(("", port), DSPCompilerHandler) as httpd:
        try:
            httpd.serve_forever()
        except KeyboardInterrupt:
            print("\nServer stopped.")
            httpd.shutdown()

if __name__ == "__main__":
    main()
