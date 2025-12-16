import sys
import re

for line in sys.stdin:
    line = re.sub(r'xob5D3OdsbMJAVVzLx4I6v4kuGjhpMl5AYdCcOpTupJjAIvKYArvEFChbBlSjbzp', 'REDACTED', line)
    sys.stdout.write(line)
