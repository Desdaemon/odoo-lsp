from odoo import models


class Sieve(models.Model):
    _name = 'bakery.sieve'

    def sift(self):
        from os import pa
        #                ^cursor
