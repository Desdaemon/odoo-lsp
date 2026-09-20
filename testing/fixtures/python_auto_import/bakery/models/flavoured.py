"""Flavours."""

from odoo import models


class Flavour(models.Model):
    _name = 'bakery.flavour'

    def taste(self, notes=defaultdi):
        return notes
