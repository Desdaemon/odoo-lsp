from odoo import models


class Crumb(models.Model):
    _name = 'bakery.crumb'

    def off_an_instance(self):
        peel = 'lemon'
        peel.spl
        #       ^complete split splitlines

    def off_the_class(self):
        str.spl
        #      ^complete split splitlines

    def hovers_off_the_class(self):
        str.split
        #     ^hover (method) def split(self: LiteralString, sep: LiteralString | None = ..., maxsplit: SupportsIndex = ...) -> list[LiteralString]

    def off_a_receiver_that_spells_no_name(self):
        self.env['bakery.bread'].tally
        #                             ^complete tally


def outside_any_class():
    label = 'fine'
    label.spl
    #        ^complete split splitlines
