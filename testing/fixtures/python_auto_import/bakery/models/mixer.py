from collections import abc
from odoo import models


class Mixer(models.Model):
    _name = 'bakery.mixer'

    def mix(self):
        return abc.A
        #           ^cursor
