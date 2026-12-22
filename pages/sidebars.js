module.exports = {
  docs: [
    'README',
    'motivation',
    'tree',
    'yaml',
    'hocon',
    {
      type: 'category',
      label: 'Psi',
      link: { type: 'doc', id: 'psi/README' },
      items: [
        'psi/syntax',
        'psi/merging',
        'psi/substitutions',
        'psi/directives',
        'psi/secrets',
        'psi/errors',
        'psi/caveats',
        'psi/differences',
        'psi/editors',
        'psi/api',
        'psi/extending',
        'psi/java',
      ],
    },
    'compatibility',
  ],
};
