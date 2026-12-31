import * as React from 'react';

type Props = {
  title: string;
  items: string[];
};

export const List: React.FC<Props> = ({ title, items }) => (
  <section>
    <h1>{title}</h1>
    <ul>
      {items.map((it) => (
        <li key={it}>{it}</li>
      ))}
    </ul>
  </section>
);

export default List;
