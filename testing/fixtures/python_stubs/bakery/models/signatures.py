import datetime as clock
import os.path

from odoo import models


class Loaf(models.Model):
    _name = 'bakery.loaf'

    def crust(self):
        return os.path.join()

    def slice(self):
        return clock.date()
