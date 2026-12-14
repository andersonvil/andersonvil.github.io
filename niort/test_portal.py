import io
import json
import os
import secrets
import sys
import tempfile
import threading
import unittest
import zipfile
from pathlib import Path
from unittest.mock import patch

from admin import cross_check, read_roster
from eu_host import application_for, load, signature
from preview import demo
from resources import sync
from server import END, app_for, mailer, permitted, production_app
from store import SITE, replace_roster, revoke, student_key, transaction

sys.path.insert(0,str(SITE/'scripts'))
from guard_niort import inspect

ORIGIN = 'https://campus.example'
HEADERS = {'Origin':ORIGIN, 'X-Niort-Client':'192.0.2.1'}


class Portal(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.path = Path(tmp.name)/'test.sqlite3'
        self.key = secrets.token_bytes(32)
        demo(self.path)
        self.both = student_key(self.key,'000001')
        self.micro = student_key(self.key,'000002')
        self.rights = {self.both:1, self.micro:0}
        replace_roster(self.path,self.rights)
        self.now = END-86400
        self.inbox = []
        self.client = app_for(self.path, self.key, ORIGIN, clock=lambda:self.now).test_client()

    def email_client(self,send):
        return app_for(self.path, self.key, ORIGIN, mode='email', send=send, clock=lambda:self.now).test_client()

    def get(self, url, **kwargs):
        resp = self.client.open(url,base_url=ORIGIN,**kwargs)
        self.assertIn('private, no-store',resp.headers['Cache-Control'])
        return resp

    def post(self, url='/login', **data):
        return self.get(url,method='POST',data=data,headers=HEADERS,
                        content_type='application/x-www-form-urlencoded')

    def login(self,code='000001'):
        res = self.post(student=code)
        self.assertEqual(res.status_code,303)
        self.assertEqual(res.location,'/courses')
        self.assertIsNone(self.client.get_cookie('__Host-challenge',domain='campus.example'))
        for flag in ('Secure','HttpOnly','SameSite=Lax','Max-Age=28800'):
            self.assertIn(flag,res.headers['Set-Cookie'])

    def test_denial(self):
        for url in ('/courses','/courses/micro','/courses/metrics'):
            self.assertEqual(self.get(url).status_code,303)
        for url in ('/download/3','/open/3'):
            for options in ({},{'method':'HEAD'},{'headers':{'Range':'bytes=1-3'}}):
                self.assertEqual(self.get(url,**options).status_code,401)
        self.assertEqual(self.get('/login',method='POST',data={'student':'000001'}).status_code,403)
        self.assertEqual(self.get('/?student=000001').status_code,400)
        bad = [self.post(student=c) for c in ('000003','123','１２３４５６','000001 ','000001@example.org')]
        self.assertTrue(all(r.status_code==401 and r.data==bad[0].data for r in bad))
        self.assertNotIn(b'000003', bad[0].data)

    def test_scope_and_signout(self):
        self.login('000002')
        self.assertNotIn(b'Econometrics',self.get('/courses').data)
        self.assertEqual(self.get('/courses/micro').status_code,200)
        for url in ('/courses/metrics','/download/3','/open/3','/open/..%2fadmin','/download/unknown'):
            for opts in ({},{'method':'HEAD'},{'headers':{'Range':'bytes=1-3'}}):
                self.assertEqual(self.get(url,**opts).status_code,404)
        self.assertEqual(self.get('/logout',method='POST',data={'x':'x'}).status_code,403)
        cookie = self.client.get_cookie('__Host-niort',domain='campus.example').value
        self.assertEqual(self.post('/logout').status_code,303)
        self.client.set_cookie('__Host-niort',cookie,domain='campus.example')
        self.assertEqual(self.get('/open/0').status_code,401)

    def test_revoke_and_import(self):
        self.login()
        replace_roster(self.path,self.rights)
        self.assertIn(b'Econometrics',self.get('/courses').data)
        self.assertEqual(self.get('/courses/metrics').status_code,200)
        self.assertEqual(self.get('/open/3').status_code,200)
        with transaction(self.path) as db:
            revoke(db,self.both)
        self.assertEqual(self.get('/open/3').status_code,401)
        self.client.delete_cookie('__Host-niort',domain='campus.example')
        self.login()
        replace_roster(self.path,{self.both:0})
        self.assertEqual(self.get('/open/3').status_code,401)
        self.client.delete_cookie('__Host-niort',domain='campus.example')
        self.now += 60
        self.login()
        self.assertEqual(self.get('/open/3').status_code,404)
        replace_roster(self.path,{})
        self.assertEqual(self.get('/open/0').status_code,401)

    def test_expiry(self):
        self.login()
        self.now += 1800
        self.assertEqual(self.get('/open/0').status_code,401)
        self.client.delete_cookie('__Host-niort',domain='campus.example')
        self.login()
        for i in range(31):
            self.now += 900
            self.assertEqual(self.get('/open/0').status_code,200)
        self.now += 900
        self.assertEqual(self.get('/open/0').status_code,401)
        self.now = END
        self.assertEqual(self.post(student='000001').status_code,429)

    def test_rate(self):
        for _ in range(5):
            self.assertEqual(self.post(student='invalid').status_code,401)
        self.assertEqual(self.post(student='000001').status_code,429)
        self.now += 60
        self.login()
        with transaction(self.path) as db:
            for i in range(54):
                self.assertTrue(permitted(db,str(i),self.now))
            self.assertFalse(permitted(db,'new',self.now))

    def test_id_only_default(self):
        with patch.dict(os.environ,{},clear=True), patch('server.mailer') as factory:
            for mode in (None, 'id'):
                if mode:
                    os.environ['NIORT_MODE']=mode
                self.client = production_app(self.path,self.key,ORIGIN).test_client()
                self.assertNotIn(b'Verification code',self.get('/').data)
                self.assertEqual(self.post('/verify',pin='12345678').status_code,404)
                self.login()
                self.assertEqual(self.get('/open/3').status_code,200)
            factory.assert_not_called()
            with transaction(self.path) as db:
                self.assertEqual(db.execute('SELECT count(*) FROM challenges').fetchone()[0],0)
            for invalid in ('unknown','email'):
                os.environ['NIORT_MODE']=invalid
                factory.return_value=None
                with self.assertRaises(ValueError):
                    production_app(self.path,self.key,ORIGIN)

    def test_shared_classroom(self):
        rights = {student_key(self.key,f'{i:06}'):int(i<=9) for i in range(1,17)}
        replace_roster(self.path,rights)
        for i in range(1,17):
            self.login(f'{i:06}')
            self.assertEqual(self.get('/open/3').status_code,200 if i<=9 else 404)

    def test_eu_worker(self):
        home = self.path.parent/'sample'
        folder = home/'niort-portal'
        folder.mkdir(parents=True)
        db = folder/'portal.sqlite3'
        db.write_bytes(self.path.read_bytes())
        (folder/'portal.mac').write_bytes(signature(self.key, db))
        (home/'niort.key').write_bytes(self.key)
        origin = 'https://sample.eu.pythonanywhere.com'
        app = load(home)
        client = app.test_client()
        self.assertEqual(client.get('/',base_url=origin.replace('https:', 'http:')).status_code,403)
        self.assertEqual(client.get('/',base_url=origin).status_code,200)
        def login(headers):
            return client.post('/login',base_url=origin,headers={'Origin':origin,**headers},
                               data={'student':'000002'})
        self.assertEqual(login({'X-Niort-Client':'192.0.2.2'}).status_code,403)
        self.assertEqual(login({'X-Real-IP':'192.0.2.1','X-Niort-Client':'ignored'}).status_code,303)
        self.assertEqual(client.get('/open/0',base_url=origin).status_code,200)
        self.assertEqual(client.get('/open/3',base_url=origin).status_code,404)
        self.assertEqual(client.get('/portal.sqlite3',base_url=origin).status_code,404)
        self.assertEqual(client.get('/niort.key',base_url=origin).status_code,404)
        self.assertEqual(db.read_bytes(), self.path.read_bytes())
        (home/'niort.key').write_bytes(secrets.token_bytes(32))
        with self.assertRaises(ValueError):
            load(home)

    def test_email(self):
        sent = threading.Event()
        box = []
        def fake_send(code,pin):
            box.append(pin)
            sent.set()
        self.client = self.email_client(fake_send)
        unknown = self.post(student='000003')
        valid = self.post(student='000001')
        self.assertEqual(unknown.data,valid.data)
        self.assertEqual(self.get('/open/0').status_code,401)
        self.assertTrue(sent.wait(2))
        self.assertEqual(len(box),1)
        self.assertEqual(self.post('/verify',pin=box[0]).status_code,303)
        self.assertEqual(self.get('/open/3').status_code,200)
        self.assertEqual(self.post('/verify',pin=box[0]).status_code,401)

    def test_delivery_required(self):
        with self.assertRaises(ValueError):
            self.email_client(None)
        with patch.dict(os.environ,{},clear=True), self.assertRaises(ValueError):
            mailer()
        with patch.dict(os.environ,dict(NIORT_MAIL_DOMAIN='etud.uco.fr',
                NIORT_SMTP_HOST='mail.example',NIORT_SMTP_USER='test@example.org',
                NIORT_SMTP_PASSWORD='synthetic')), patch('server.smtplib.SMTP_SSL') as smtp, \
                patch('server.OUTBOX.submit',side_effect=lambda fn,*args:fn(*args)):
            self.client = self.email_client(mailer())
            self.post(student='000003')
            smtp.assert_not_called()
            self.post(student='000001')
            message = smtp.return_value.__enter__.return_value.send_message.call_args.args[0]
            self.assertTrue(str(message['To'])=='000001@etud.uco.fr')
            self.assertEqual(self.get('/open/0').status_code,401)
            os.environ['NIORT_MAIL_DOMAIN']='example.org'
            with self.assertRaises(ValueError):
                mailer()

    def test_challenge_bound_to_browser_and_revocable(self):
        self.client = self.email_client(lambda code,pin: self.inbox.append(pin))
        self.post(student='000001')
        old = self.inbox.pop()
        first = self.client
        self.client = self.email_client(lambda *_: None)
        self.assertEqual(self.post('/verify',pin=old).status_code,401)
        self.client = first
        self.post(student='000001')
        with transaction(self.path) as db:
            self.assertEqual(db.execute('SELECT count(*) FROM challenges').fetchone()[0],1)
            revoke(db,self.both)
        self.assertEqual(self.post('/verify',pin=self.inbox.pop()).status_code,401)
        self.assertEqual(self.get('/open/0').status_code,401)

    def test_four_wrong_codes_cancel(self):
        self.client = self.email_client(lambda code,pin: self.inbox.append(pin))
        self.post(student='000001')
        pin = self.inbox.pop()
        for _ in range(4):
            self.assertEqual(self.post('/verify',pin='00000000' if pin!='00000000' else '11111111').status_code,401)
        self.now += 60
        self.assertEqual(self.post('/verify',pin=pin).status_code,401)

    def test_expired_email(self):
        sent = threading.Event()
        pins = []
        def fake_send(code,pin):
            pins.append(pin)
            sent.set()
        self.client = self.email_client(fake_send)
        self.post(student='000001')
        self.assertTrue(sent.wait(2))
        self.now += 300
        self.assertEqual(self.post('/verify',pin=pins[0]).status_code,401)
        self.assertEqual(self.get('/open/3').status_code,401)

    def test_guard(self):
        for name,body in [('notes.map',b'{}'),('files/teaching/niort/x.pdf',b'sample'),
                          ('app.js',b'const link="&#x2F;files&#x2F;teaching/niort/data"'),
                          ('export.csv',b'000001,x\n000002,y\n000003,z\n'),('student_ids.xlsx',b''),
                          ('secret.bin',b'SQLite format 3\x00')]:
            with self.assertRaises(ValueError):
                inspect(name,body)
        f = io.BytesIO()
        with zipfile.ZipFile(f,'w') as archive:
            archive.writestr('folder/roster.csv',b'sample')
        with self.assertRaises(ValueError):
            inspect('books.zip',f.getvalue())

    def test_bad_roster(self):
        import openpyxl
        codes = [f'{i:06}' for i in range(1,17)]
        headers = [('2026–2027',),(),('Code étudiant','','','Microeconomics III','Econometrics')]
        class Sheet:
            def __init__(self,rows):
                self.rows=rows
            def iter_rows(self,**_):
                return iter(headers+self.rows)
        class Book(list):
            sheetnames=['Autorisations','Micro III','Econometrie']
            def close(self):
                pass
        rows=[(c,None,None,'Oui','Oui' if i < 9 else 'Non') for i,c in enumerate(codes)]
        lists=[[(c,) for c in codes],[(c,) for c in codes[:9]]]
        book=Book([Sheet(rows),Sheet(lists[0]),Sheet(lists[1])])
        with patch.object(openpyxl,'load_workbook',return_value=book):
            self.assertEqual(len(read_roster(self.path,self.key)),16)
            md = self.path.with_suffix('.md')
            header = '# 2026–2027\n| Code étudiant | Prénom | Nom | Microeconomics III | Econometrics |\n|---|---|---|---|---|\n'
            table = ''.join(f'| {c} | | | Oui | {r} |\n' for c,_,_,_,r in rows)
            md.write_text(header+table, encoding='utf8')
            self.assertEqual(len(cross_check(md,self.key)),16)
            md.write_text(header+table.replace('Oui | Oui','Oui | Non',1),encoding='utf8')
            with self.assertRaises(ValueError):
                cross_check(md,self.key)
            for bad in [rows[:-1],rows+[rows[0]],[rows[1]]+rows[1:],
                        [('123',None,None,'Oui','Oui')]+rows[1:],
                        [('000001',None,None,'Oui','Non')]+rows[1:]]:
                book[0]=Sheet(bad)
                with self.assertRaises(ValueError):
                    read_roster(self.path,self.key)

    @unittest.skipUnless(os.getenv('NIORT_TEST_PLAN'), 'private local check only')
    def test_all_materials(self):
        plan = Path(os.environ['NIORT_TEST_PLAN'])
        sync(self.path,plan)
        sync(self.path,plan)
        self.login()
        with transaction(self.path) as db:
            rows = db.execute('SELECT * FROM files').fetchall()
        self.assertEqual(len(rows),104)
        self.assertEqual(sum(r['course']=='micro' for r in rows),34)
        self.assertEqual(sum(r['name'].endswith('.pdf') for r in rows),37)
        self.assertEqual(sum(r['name'].endswith('.zip') for r in rows),12)
        # Exercise the actual EU WSGI adapter with the real materials and synthetic rights.
        origin = 'https://sample.eu.pythonanywhere.com'
        app = application_for(self.path, self.key, 'sample')
        for code, both in [('000002',False), ('000001',True)]:
            client = app.test_client()
            signed_in = client.post('/login', base_url=origin,
                headers={'Origin':origin, 'X-Real-IP':'192.0.2.16'},data={'student':code})
            self.assertEqual(signed_in.status_code,303)
            for row in rows:
                allowed = both or row['course']=='micro'
                res = client.get('/download/'+row['id'],base_url=origin,headers={'Range':'bytes=0-4'})
                self.assertEqual(res.status_code,206 if allowed else 404)
                if allowed:
                    self.assertEqual(res.data,row['body'][:5])
            self.assertEqual(client.get('/courses/micro',base_url=origin).data.count(b'/download/'),34)
            self.assertEqual(client.get('/courses/metrics',base_url=origin).data.count(b'/download/'),70 if both else 0)
        for row in rows:
            url = '/download/'+row['id']
            body = row['body']
            res = self.get(url)
            self.assertEqual(res.status_code,200)
            self.assertTrue(body and body==res.data)
            self.assertIn('attachment',res.headers['Content-Disposition'])
            self.assertEqual(self.get(url,method='HEAD').data,b'')
            partial = self.get(url,headers={'Range':'bytes=0-3'})
            self.assertEqual((partial.status_code,partial.data),(206,body[:4]))
            view = self.get('/open/'+row['id'])
            self.assertTrue(body==view.data)
            if row['name'].endswith('.html'):
                self.assertIn('sandbox allow-scripts',view.headers['Content-Security-Policy'])
            if row['name'].endswith('.zip'):
                with zipfile.ZipFile(io.BytesIO(body)) as z:
                    self.assertIsNone(z.testzip())
        bad = json.loads(plan.read_text('utf8'))
        bad['resources'][0]['classification'] = 'confidential'
        copy = self.path.with_name('invalid.json')
        copy.write_text(json.dumps(bad))
        with self.assertRaises(ValueError):
            sync(self.path,copy)
        self.assertEqual(self.get(url).status_code,200)


if __name__ == '__main__':
    unittest.main()
