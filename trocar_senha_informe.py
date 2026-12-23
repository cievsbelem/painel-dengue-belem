"""Gera SENHA_SAL e SENHA_HASH para a aba Informe Semanal (informe.js).
Uso: python trocar_senha_informe.py   (a senha é pedida sem aparecer na tela)
Depois, substitua os dois valores no início de informe.js e publique."""
import getpass, hashlib, os
senha = getpass.getpass("Nova senha da equipe: ")
if senha != getpass.getpass("Repita a senha: "):
    raise SystemExit("As senhas não conferem.")
sal = os.urandom(16)
hash_ = hashlib.pbkdf2_hmac("sha256", senha.encode("utf-8"), sal, 600000)
print(f'const SENHA_SAL = "{sal.hex()}";')
print(f'const SENHA_HASH = "{hash_.hex()}";')
